#!/usr/bin/env python3
"""GraphLogStore and ge against one model, and against each other.

  compare.py build             builds the drivers
  compare.py verdicts [n]      what random and damaged operations are
  compare.py receive [n]       GraphLogStore gets other devices' changes in
                               any order, and edits, sometimes with ge;
                               ge's code replays them in another order
  compare.py together [n]      ge and GraphLogStore edit one graph, each on
                               its own device, and exchange their changes

  compare.py large [n]         the same with commands that write changes of
                               more than 4 MB

n is the number of runs. The model is graph_log.py. Set GE to a ge to use
another than the last build.
"""

import copy
import pathlib
import random
import re
import shutil
import sqlite3
import sys
import tempfile
import time
from collections import Counter, namedtuple

sys.path.insert(0, str(pathlib.Path(__file__).resolve().parent.parent))
import drivers  # noqa: E402
import graph_log as g  # noqa: E402

NOW = 1_760_000_000_000
GRAPH = bytes(range(16))
SYSTEM = set(re.findall(r'"([0-9A-Za-z]{12})"', (
    pathlib.Path(__file__).resolve().parent.parent.parent /
    "shared/system-nodes.json").read_text()))
NODES = ["n%011d" % i for i in range(5)] + [g.ORIGIN]


def device(rng):
    return rng.randbytes(16)


def some_tags(rng, tags, own):
    """Mostly tags that exist, and sorted as they must be. The first own ones
    are those of the same change."""
    known = tags + list(range(own))
    chosen = rng.sample(known, min(len(known), rng.choice((0, 1, 1, 2, 6))))
    if rng.random() < 0.1:
        chosen.append((rng.choice(tags)[0] if tags else device(rng),
                       rng.choice((0, 1, 999, 2 ** 63 - 1))))
    if rng.random() < 0.003:
        chosen.append(own)
    return sorted({t if type(t) is int else (*t,) for t in chosen},
                  key=g.encode)


def some_action(rng, tags, own, stamp):
    kind = rng.choice((1, 1, 1, 2, 3, 3, 4, 5, 5))
    node = rng.choice(NODES)
    if kind < 3:
        a = {0: kind, 1: node, 2: rng.choice(NODES), 3: rng.choice(NODES)}
        return a if kind == 1 else {**a, 4: some_tags(rng, tags, own)}
    if kind == 3:
        when = [rng.choice((-2 ** 63, -5, 0, stamp[0] - 9, stamp[0],
                            stamp[0] + 9, 2 ** 63 - 1)),
                rng.choice((0, 1, 2 ** 32 - 1))]
        return {0: 3, 1: node, **({5: when} if rng.random() < 0.5 else {}),
                **({6: when[0]} if rng.random() < 0.3 else {})}
    if kind == 4:
        return {0: 4, 1: node, 4: some_tags(rng, tags, own)}
    if rng.random() < 0.3:
        content = {2: g.NULL}
    else:
        text = rng.choice((b"", b"a", b"b", bytes([255])))
        content = {2: g.sha(text), 3: len(text),
                   **({4: text} if rng.random() < 0.8 else {})}
    return {0: 5, 1: node, **content, 5: some_tags(rng, tags, own)}


ODD = [0, 1, 2, 23, 24, 2 ** 32 - 1, 2 ** 32, 2 ** 63 - 1, 2 ** 63,
       2 ** 64 - 1, -1, 1439, 1440, -1439, -1440, -2 ** 63, -2 ** 63 - 1, -2 ** 64, b"", b"x" * 16,
       b"x" * 32, "", "0" * 12, "0" * 11, "-" * 12, [], [[]], {}, g.NULL,
       g.TRUE, g.Other([0xf4]), g.Other([0xf7]), g.Other([0xf9, 0x7e, 0]),
       g.Tagged((2, b"x")), {0: 0}, [0, 0], [[b"x" * 16, 0]], [0], [1, 0],
       [[b"x" * 16, 0], 0], b"x" * 8]


def mutate(rng, value, depth=0):
    """Changes something somewhere in a value"""
    if isinstance(value, dict) and value and rng.random() < 0.85:
        value = dict(value)
        key = rng.choice(list(value))
        choice = rng.random()
        if choice < 0.12:
            del value[key]
        elif choice < 0.24:
            value[rng.choice((*range(11), 23, 24, 2 ** 63, -1, "k", b""))] = \
                copy.deepcopy(rng.choice(ODD))
        else:
            value[key] = mutate(rng, value[key], depth + 1)
        return value
    if isinstance(value, list) and value and rng.random() < 0.85:
        value = list(value)
        i = rng.randrange(len(value))
        choice = rng.random()
        if choice < 0.1:
            value.insert(i, value[i])
        elif choice < 0.2:
            rng.shuffle(value)
        elif choice < 0.3:
            del value[i]
        else:
            value[i] = mutate(rng, value[i], depth + 1)
        return value
    if type(value) is int and rng.random() < 0.3:
        return max(-2 ** 64, min(2 ** 64 - 1, value + rng.choice((-1, 1))))
    if type(value) is bytes and value and rng.random() < 0.3:
        return value[:-1] + bytes([value[-1] ^ 1])
    if rng.random() < 0.05:
        for _ in range(rng.randrange(20)):
            value = [value]
        return value
    return copy.deepcopy(rng.choice(ODD))


def damage(rng, data):
    """Changes some bytes"""
    data = bytearray(data)
    for _ in range(rng.choice((1, 1, 2))):
        data = data or bytearray(b"x")
        i = rng.randrange(len(data))
        choice = rng.random()
        if choice < 0.2:
            del data[i]
        elif choice < 0.4:
            data.insert(i, rng.randrange(256))
        elif choice < 0.5:
            del data[i:]
        elif choice < 0.7:
            data[i] ^= 1 << rng.randrange(8)
        else:
            data[i] = rng.choice((0xf4, 0xf5, 0xf8, 0xf9, 0xfa, 0xfb, 0xff,
                                  0x18, 0x1b, 0x5f, 0x9f, 0xbf, 0xc0, 0x80))
    return bytes(data)


def written_by(rng):
    """The program and the zone"""
    return {8: rng.choice(("", "ge 1", "nodal", "x" * 65,
                           "e\N{COMBINING ACUTE ACCENT}")),
            9: rng.choice((0, 60, -300, 345, 1439, -1439))}


def odd_operation(rng):
    tags = [(rng.randbytes(16), i) for _ in range(3) for i in range(2)]
    fields = {0: 1, 1: device(rng), 2: device(rng), 3: NOW, 4: 0,
              5: [some_action(rng, tags, i, (NOW, 0))
                  for i in range(rng.randrange(4))], 7: rng.randbytes(8),
              **written_by(rng)}
    if rng.random() < 0.3:
        del fields[2]
    if rng.random() < 0.3:
        fields[6] = g.TRUE
    if rng.random() < 0.15:
        fields[0] = 2
    for _ in range(rng.choice((0, 1, 1, 2, 3))):
        if fields.get(5) and type(fields[5]) is list and rng.random() < 0.7:
            i = rng.randrange(len(fields[5]))
            fields[5][i] = mutate(rng, fields[5][i])
        else:
            changed = mutate(rng, fields)
            fields = changed if isinstance(changed, dict) else fields
    data = g.encode(fields)
    return damage(rng, data) if rng.random() < 0.15 else data


def verdicts(runs):
    swift, seen, wrong = drivers.Swift(), Counter(), []
    for seed in range(max(1, runs // 1000)):
        rng = random.Random(seed)
        operations = [odd_operation(rng) for _ in range(1000)]
        found = zip(operations, map(g.classify, operations),
                    swift.verdicts(operations),
                    drivers.haskell_verdicts(operations), strict=True)
        for data, (verdict, name, _), mine, ges in found:
            seen[verdict] += 1
            model = "%s:%s" % (verdict, (name or b"").hex())
            if not model == mine == ges:
                wrong.append((model, mine, ges, data.hex()))
    swift.close()
    return wrong, seen


# Receiving

Segment = namedtuple("Segment", "device first last tag changes")


def large_content(rng):
    return bytes([rng.randrange(256)]) * (5 * 2 ** 19)


class Writer:
    """Another device, whose changes and segments are made here"""

    def __init__(self, rng):
        self.id, self.log, self.wall = device(rng), [], NOW - 1000
        self.previous, self.segments, self.position = None, [], 0

    def write(self, rng, tags, stamps, now, large):
        self.wall += rng.choice((0, 1, 500, 500, 70_000))
        if rng.random() < 0.1:
            self.wall = now + g.MAX_DRIFT + rng.choice((0, 0, 1))
        if rng.random() < 0.05:
            self.wall += rng.choice((-10_000, 400_000))
        stamp = self.wall, rng.choice((0, 1, 2 ** 32 - 2, 2 ** 32 - 1))
        if stamps and rng.random() < 0.2:
            stamp = rng.choice(stamps)
        stamps.append(stamp)
        actions = [some_action(rng, tags, i, stamp)
                   for i in range(rng.randrange(5))]
        if large and rng.random() < 0.2:
            for i in range(2):
                text = large_content(rng)
                actions.append({
                    0: 5, 1: rng.choice(NODES), 2: g.sha(text), 3: len(text),
                    4: text, 5: some_tags(rng, tags, len(actions))})
        fields = {0: 1, 1: self.id, 3: stamp[0], 4: stamp[1], 5: actions,
                  7: rng.randbytes(8), **written_by(rng),
                  **({2: self.previous} if self.previous else {}),
                  **({6: g.TRUE} if rng.random() < 0.2 else {})}
        odd = rng.random()
        if odd < 0.08:
            changed = mutate(rng, {k: v for k, v in fields.items()
                                   if k not in (0, 7)})
            if isinstance(changed, dict):
                fields = {**{k: fields[k] for k in (0, 7, 8, 9)}, **changed}
        elif odd < 0.1:
            fields[0] = 2
        data = g.encode(fields)
        _, name, _ = g.classify(data)
        self.log.append(data)
        if name:
            self.previous = name
            tags += [(name, i) for i in range(len(actions))]

    def segment(self, rng):
        """New, or made before, or one with all changes of some others"""
        choice = rng.random()
        if self.segments and choice < 0.1:
            return rng.choice(self.segments)
        if self.segments and choice < 0.25:
            i = rng.randrange(len(self.segments))
            merged = self.segments[i:i + rng.randint(1, 3)]
            first = min(s.first for s in merged)
            last = max(s.last for s in merged)
            changes = [c for s in merged for c in s.changes]
        else:
            count = min(len(self.log), rng.choice((1, 1, 2, 5, 20)))
            changes = rng.sample(self.log, count)
            first, last = self.position + 1, self.position + count
            self.position = last
        rng.shuffle(changes)
        made = Segment(self.id, first, last, rng.randbytes(16), changes)
        self.segments.append(made)
        return made


def send(swift, store, s, now):
    data = g.encode([1, GRAPH, s.device, s.first, s.last, s.changes])
    swift(store, now=now, receive=data.hex(), device=s.device.hex(),
          positions=[s.first, s.last], tag=s.tag.hex())


def own_edits(rng, large=False):
    edits = []
    for _ in range(rng.choice((1, 1, 2, 5))):
        kind = rng.choice(("insert", "insert", "remove", "delete", "add",
                           "set", "set", "clear"))
        count = 3 if kind in ("insert", "remove") else 1
        edit = {"kind": kind, "nodes": [rng.choice(NODES)
                                        for _ in range(count)]}
        if kind == "set":
            edit["text"] = rng.choice(("", "a", "b"))
        if kind == "add" and rng.random() < 0.5:
            edit["created"] = [rng.choice((-5, NOW, 2 ** 62)), 7]
        if not (kind == "delete" and edit["nodes"] == [g.ORIGIN]) and \
                not (kind in ("set", "clear") and
                     edit["nodes"] == [g.ORIGIN]):
            edits.append(edit)
    if large and rng.random() < 0.3:
        edits += [{"kind": "fill", "nodes": [n],
                   "size": 5 * 2 ** 19 + rng.randrange(99)}
                  for n in rng.sample(NODES[:-1], 2)]
    return edits


OWN = b"this change"


def expected_change(store, stamp, imported, edits):
    """The actions that merge-semantics.md has a writer write"""
    state, done = copy.deepcopy(store.state), []

    def act(*a):
        # One action at a time, with its place in the change
        state.apply_one((OWN, len(done)), a, stamp, imported)
        if a[0] in (2, 4, 5):
            a = *a[:-1], [i if n == OWN else (n, i) for n, i in a[-1]]
        done.append(a)

    def ensure(n):
        if not state.exists(n):
            act(3, n, None)

    def remove(edge):
        tags = sorted(t for t, e in state.edges.items() if e == edge)
        if tags:
            act(2, edge, tags)

    for e in edits:
        n = e["nodes"][0]
        if e["kind"] == "insert":
            ensure(n)
            ensure(e["nodes"][2])
            act(1, tuple(e["nodes"]))
        elif e["kind"] == "remove":
            remove(tuple(e["nodes"]))
        elif e["kind"] == "add":
            act(3, n, tuple(e["created"]) if "created" in e else None)
        elif e["kind"] == "delete":
            for edge in sorted({x for x in state.edges.values() if n in x}):
                remove(edge)
            tags = sorted(t for t, x in state.nodes.items() if x == n)
            if tags:
                act(4, n, tags)
            versions = state.versions(n)
            if any(v[1] for v in versions.values()):
                act(5, n, (None, None, None), sorted(versions))
        else:
            content = None, None, None
            if e["kind"] != "clear":
                text = b"A" * e["size"] if "size" in e else e["text"].encode()
                content = g.sha(text), len(text), text
            versions = state.versions(n)
            if {v[1] for v in versions.values()} | (
                    set() if versions else {None}) == {content[0]}:
                continue
            if content[0]:
                ensure(n)
            act(5, n, content, sorted(versions))
    return done


def connect(path):
    return sqlite3.connect(path)


def segments_read(db):
    """{name: the ids of its changes}"""
    found = {}
    for *name, change in db.execute(
            "SELECT s.device, s.first, s.last, s.tag, c.id FROM segment s "
            "LEFT JOIN segment_change x ON x.segment = s.n "
            "LEFT JOIN change c ON c.n = x.change"):
        ids = found.setdefault(tuple(name), set())
        if change:
            ids.add(change)
    return {k: frozenset(ids) for k, ids in found.items()}


def compare_store(path, store, segments):
    """Every table that receiving and writing decide"""
    db = connect(path)
    try:
        found = {**g.tables(db), "change": g.stored(db),
                 "segment": segments_read(db)}
        problems = list(g.differences(
            found, {**store.tables(), "segment": segments}))
        meta = dict(db.execute("SELECT * FROM meta"))
        previous = db.execute("SELECT id FROM change WHERE n = ?",
                              (meta.get("previous"),)).fetchone() or (None,)
        for what, a, b in (
                ("clock", (meta["hlc_wall"], meta["hlc_counter"]),
                 store.clock),
                ("previous", previous[0], store.previous)):
            if a != b:
                problems.append("%s: %s, not %s" % (what, a, b))
        return problems
    finally:
        db.close()


def count_arrival(store, data, seen):
    """Counts the cases that this comparison is for."""
    verdict, name, change = g.classify(data)
    seen["received"] += 1
    if name is None or store.log.get(name, g.NAMED_ROW).state != g.NAMED:
        seen["without an id" if name is None else "received again"] += 1
        return
    seen[verdict] += 1
    if any(t[0] == name for t in store.state.dead):
        seen["%s, after a removal of its facts" % verdict] += 1
    if verdict == "valid" and any(
            r.data and (r.wall, r.counter) == change.stamp
            for r in store.log.values()):
        seen["with the clock of another"] += 1
    if len(data) > g.ITEM_CAP:
        seen["larger than the item cap"] += 1


def receive_run(swift, program, seed, scratch, seen):
    rng = random.Random(seed)
    now, shared, large = NOW, rng.random() < 0.2, seed % 50 == 7
    path = scratch / ("receive-%d" % seed)
    swift(seed, open=str(path), create=True, mode="synced", now=now,
          graph=GRAPH.hex(),
          **({"itemCap": 200} if rng.random() < 0.5 else {}))
    file = path / "graph.sqlite3"

    def ask(question):
        db = connect(file)
        try:
            return question(db)
        finally:
            db.close()

    def added():
        log = ask(g.stored)
        return [log[n].data for n in ask(g.order) if n not in store.log]

    def wrote(data, now=None):
        name = store.wrote(data, now)
        tags.extend((name, i) for i in range(len(g.classify(data)[2].actions)))
        stamps.append(store.clock)

    store = g.Store(ask(lambda db: dict(
        db.execute("SELECT * FROM meta")))["device_id"])
    writers = [Writer(rng) for _ in range(rng.randint(1, 3))]
    tags, stamps, segments = [], [], {}
    for _ in range(rng.randint(5, 60)):
        now += rng.choice((0, 0, 1, 300, 5_000, -2_000))
        if rng.random() < 0.02:
            now += rng.choice((-100_000, 500_000))
        what = rng.random()
        w = rng.choice(writers)
        if what < 0.4:
            w.write(rng, tags, stamps, now, large)
        elif what < 0.7 and w.log:
            s = w.segment(rng)
            if rng.random() < 0.2:
                continue  # It comes later, or never
            send(swift, seed, s, now)
            ids = set()
            for data in s.changes:
                count_arrival(store, data, seen)
                ids.add(store.receive(data, now)[0])
            segments[s[:4]] = frozenset(ids - {None})
        elif what < 0.75:
            swift(seed, now=now, rebuild=True)
            store.rebuild(now, ask(g.order))
            seen["rebuilds"] += 1
        elif what < 0.79:
            # As if a program that didn't know them had received some
            db = connect(file)
            for name, r in store.log.items():
                if r.state == g.APPLIED and r.device != store.own and \
                        rng.random() < 0.3:
                    db.execute(
                        "UPDATE change SET state = 2, previous = NULL, "
                        "device = NULL, hlc_wall = NULL, hlc_counter = NULL "
                        "WHERE id = ?", (name,))
                    store.log[name] = g.row(g.WAITING, 0, r.data, None)
                    seen["waited for an upgrade"] += 1
            db.commit()
            db.close()
            drivers.haskell_replay(file)
            store.state = g.State()
            for name, r in store.log.items():
                if r.state == g.APPLIED:
                    store.state.apply(name, g.classify(r.data)[2])
            problems = compare_store(file, store, segments)
            assert not problems, ("without some changes", problems)
            if rng.random() < 0.5:
                swift(seed, now=now, upgraded=True)
                store.retry(now, ask(g.order), g.WAITING)
            else:
                swift(seed, now=now, rebuild=True)
                store.rebuild(now, ask(g.order))
                seen["rebuilds"] += 1
        elif shared and what < 0.9:
            # ge's changes, by the real clock
            command = ge_command(rng, NODES)
            drivers.ge(program, str(path), command)
            for data in added():
                wrote(data)
                seen["changes by ge"] += 1
        else:
            edits, imported = own_edits(rng, large), rng.random() < 0.1
            stamp = g.local_event(store.clock, now)
            wanted = expected_change(store, stamp, imported, edits)
            swift(seed, now=now, edit=edits, isImport=imported)
            new = added()
            assert len(new) == bool(wanted), ("written", edits, wanted)
            for data in new:
                _, _, change = g.classify(data)
                assert change.imported == imported
                a, b = g.shape(change.actions), g.shape(wanted)
                assert a == b, ("wrote", a - b, "not", b - a, edits)
                wrote(data, now)
                seen["own changes"] += 1
                seen["own larger than the item cap"] += \
                    len(data) > g.ITEM_CAP
        problems = compare_store(file, store, segments)
        assert not problems, problems
    copied = scratch / "copy.sqlite3"
    source, target = connect(file), sqlite3.connect(copied)
    source.backup(target)
    target.close()
    source.close()
    drivers.haskell_replay(copied)
    db = connect(copied)
    problems = g.check_database(db)
    db.close()
    copied.unlink()
    assert not problems, ("ge's replay", problems)
    seen["replayed by ge"] += 1
    shutil.rmtree(path)


# Two devices, with both programs on each

class Side:
    def __init__(self, swift, program, path, label):
        self.swift, self.program, self.label = swift, program, label
        self.path, self.file = str(path), path / "graph.sqlite3"
        swift(label, open=self.path, create=True, mode="synced",
              graph=GRAPH.hex(), now=now_ms())
        self.id, self.position = self.meta("device_id"), 0

    def ask(self, question):
        db = connect(self.file)
        try:
            return question(db)
        finally:
            db.close()

    def meta(self, key):
        return self.ask(lambda db: db.execute(
            "SELECT value FROM meta WHERE key = ?", (key,)).fetchone()[0])

    def clock(self):
        return self.meta("hlc_wall"), self.meta("hlc_counter")

    def edit(self, what, make, seen):
        """Runs one edit and checks the changes that it wrote."""
        state, before = self.ask(g.from_log), self.ask(g.stored)
        clock, previous = self.clock(), self.ask(last_own)
        make()
        problems = self.ask(g.check_database)
        assert not problems, (what, problems)
        assert self.meta("device_id") == self.id, (what, "took a new id")
        log = self.ask(g.stored)
        for name in self.ask(g.order):
            if name in before:
                continue
            verdict, _, change = g.classify(log[name].data)
            assert verdict == "valid", (what, verdict)
            assert change.device == self.id, (what, "another device")
            assert change.previous == previous, (what, "another previous")
            assert log[name].not_sent == 1, (what, "not marked as not sent")
            assert change.stamp > clock, (what, "an older time")
            clock, previous = change.stamp, name
            # The Swift edits are several in one change, and receive_run
            # knows exactly what they should write.
            if what.startswith("ge"):
                assert not (found := list(careless(state, name, change))), (
                    what, found)
            state.apply(name, change)
            seen["changes"] += 1
        assert self.clock() == clock, (what, "another clock")
        assert self.ask(last_own) == previous, (what, "another last change")

    def send(self, other, rng):
        """The other device gets the changes that it lacks, or some, in any
        order."""
        there = other.ask(g.stored)
        lacks = sorted(n for n in self.ask(g.stored) if n not in there or
                       there[n].state == g.NAMED)
        if rng is not None:
            lacks = rng.sample(lacks, rng.randint(0, len(lacks)))
        if not lacks:
            return
        log = self.ask(g.stored)
        first = self.position + 1
        self.position += len(lacks)
        send(self.swift, other.label, Segment(
            self.id, first, self.position, g.sha(b"".join(lacks))[:16],
            [log[n].data for n in lacks]), now_ms())
        problems = other.ask(g.check_database)
        assert not problems, ("after receiving", problems)

    def ge(self, command):
        return drivers.ge(self.program, self.path, command)


def last_own(db):
    """The id of the change that the database wrote last"""
    found = db.execute("SELECT id FROM change WHERE n = (SELECT value FROM "
                       "meta WHERE key = 'previous')").fetchone()
    return found and found[0]


def now_ms():
    return time.time_ns() // 1_000_000


def careless(state, name, change):
    """What merge-semantics.md asks of writers, and this change doesn't do"""
    before = copy.deepcopy(state)
    added = set()
    for i, one in enumerate(change.actions):
        kind, thing, *rest = g.resolved(name, one)
        if kind in (2, 4):
            live = {t for t, f in (state.edges if kind == 2 else
                                   state.nodes).items() if f == thing}
            if set(rest[0]) != live:
                yield "removes other tags than it saw"
        if kind == 5:
            if set(rest[1]) - set(state.versions(thing)):
                yield "replaces data that isn't there"
            if rest[0][0] and rest[0][1] <= 1024 and rest[0][2] is None:
                yield "leaves small content out"
        if kind == 1:
            added.add(thing)
            if not (state.exists(thing[0]) and state.exists(thing[2])):
                yield "adds an edge of a node that isn't there"
        state = copy.deepcopy(state)
        state.apply_one((name, i), one, change.stamp, change.imported)
    removed = {e for e in before.edges.values()
               if any(before.edges[t] == e for t in state.dead
                      if t in before.edges)}
    if removed & added & set(before.edges.values()):
        yield "removes an edge and adds it again"
    for n in {a[1] for a in change.actions if a[0] == 5}:
        a, b = ({v[1] for v in s.versions(n).values()} or {None}
                for s in (before, state))
        if a == b and len(a) == 1:
            yield "sets the data that a node has"


def ge_command(rng, nodes):
    def n():
        return "@" + rng.choice(nodes)

    def text():
        return rng.choice(("a", "b", "c", '"x y"', "by"))
    return rng.choice((
        lambda: "at %s mk %s" % (n(), text()),
        lambda: "at %s mk %s/%s" % (n(), text(), n()),
        lambda: "at %s mk *%s/%s" % (n(), n(), n()),
        lambda: "at %s rm %s" % (n(), text()),
        lambda: "at %s rm %s/%s" % (n(), text(), n()),
        lambda: "at %s rn %s %s" % (n(), text(), text()),
        lambda: "at %s mv * %s" % (n(), n()),
        lambda: "at %s cp * %s" % (n(), n()),
        lambda: "at %s dd %s" % (n(), text()),
        lambda: "mg --yes %s %s" % (n(), n()),
        lambda: "at %s split" % n(),
        lambda: "at %s sd %s" % (n(), n()),
        lambda: "at %s sd ^deleted" % n(),
        lambda: "at %s swd %s" % (n(), n()),
        lambda: "at %s describe %s" % (n(), text()),
        lambda: "tag #%s %s" % (rng.choice("st"), n()),
        lambda: "rmnf %s" % n()))()


def exchange(sides):
    """Both get every change, and must have equal tables, which a rebuild
    must not change. Returns the tables."""
    for side, other in (sides, sides[::-1]):
        side.send(other, None)
    one, two = (s.ask(g.tables) for s in sides)
    problems = list(g.differences(one, two))
    assert not problems, ("the devices differ", problems)
    for side in sides:
        before = side.ask(g.tables)
        side.swift(side.label, rebuild=True, now=now_ms())
        problems = list(g.differences(side.ask(g.tables), before))
        assert not problems, ("a rebuild", problems)
    return one


def together_run(swift, program, seed, scratch, seen):
    rng = random.Random(seed)
    root = scratch / ("together-%d" % seed)
    root.mkdir()
    sides = [Side(swift, program, root / name, "%d%s" % (seed, name))
             for name in "ab"]
    for text in "xyz":
        sides[0].ge("mk " + text)
    for _ in range(rng.randint(8, 30)):
        side = rng.choice(sides)
        what = rng.random()
        if what < 0.2:
            side.send(sides[side is sides[0]], rng)
            continue
        state, before = side.ask(g.from_log), side.ask(g.order)
        if not state.edges:
            continue
        # Mostly nodes that the commands made, sometimes system nodes
        every = {x for e in state.edges.values() for x in e} | set(
            state.nodes.values())
        chosen = every & SYSTEM if rng.random() < 0.05 else every - SYSTEM
        own = sorted(chosen or every)
        if what < 0.75:
            command = ge_command(rng, own)
            answers = []
            side.edit("ge " + command,
                      lambda: answers.append(side.ge(command)), seen)
            done, output = answers[0]
            seen["ge done" if done else "ge refused"] += 1
            # A graph can lack system nodes until all changes have come. Then
            # ge adds them first, whatever the command does.
            if not done and side.ask(g.order) != before:
                assert "added system nodes" in output and len(
                    side.ask(g.order)) == len(before) + 1, (
                    command, "refused, and wrote a change", output)
                seen["system nodes before a refusal"] += 1
            # The name of a node can hold a shorter word.
            if re.search(r"\bbug\b|SQLite|sqlite-error", output):
                raise AssertionError(command, output)
        else:
            edits = own_edits(rng)
            for e in edits:
                e["nodes"] = [rng.choice(own) for _ in e["nodes"]]
            side.edit("Swift %s" % sorted({e["kind"] for e in edits}),
                      lambda: swift(side.label, edit=edits, now=now_ms()),
                      seen)
    one = exchange(sides)
    nodes = sorted({x for e in one["edge"].values() for x in (e[0], e[2])})
    for n in rng.sample(nodes, min(4, len(nodes))):
        a, b = (s.ge("at @%s ls" % n) for s in sides)
        assert a == b, ("ls of", n, a, b)
        seen["listings"] += 1
    shutil.rmtree(root)


def large_run(swift, program, seed, scratch, seen):
    """Commands of ge whose changes are larger than the item cap"""
    rng = random.Random(seed)
    root = scratch / ("large-%d" % seed)
    root.mkdir()
    sides = [Side(swift, program, root / name, "%d%s" % (seed, name))
             for name in "ab"]
    a, b = sides
    a.ge("mk x")
    # mg keeps the node with the lower id, so this moves all edges.
    other, many, *ends = ["m%011d" % i for i in range(312)]
    edits = [{"kind": "add", "nodes": [other]}] + [
        {"kind": "insert", "nodes": [many, label, sink]}
        for label in ends for sink in ends]
    a.edit("Swift", lambda: swift(a.label, edit=edits, now=now_ms()), seen)
    a.send(b, None)
    for side, command in (
            (a, "at @%s cp * @%s" % (many, other)),
            (b, rng.choice(("rmnf @%s", "at @%s mv * @" + other,
                            "mg --yes @" + other + " @%s")) % many)):
        before = side.ask(g.stored)
        done = []
        side.edit("large " + command,
                  lambda: done.append(side.ge(command)), seen)
        size = max((len(r.data) for n, r in side.ask(g.stored).items()
                    if n not in before), default=0)
        assert done[0][0] and size > g.ITEM_CAP, (command, size, done)
        seen["%s: larger than the item cap" % re.sub(" @.*", "", re.sub(
            "at @[^ ]* ", "", command))] += 1
    exchange(sides)
    shutil.rmtree(root)


def runs_of(run, runs):
    swift, program = drivers.Swift(), drivers.ge_path()
    wrong, seen = [], Counter()
    with tempfile.TemporaryDirectory() as scratch:
        for seed in range(runs):
            try:
                run(swift, program, seed, pathlib.Path(scratch), seen)
            except (AssertionError, drivers.Refused) as e:
                wrong.append((seed, repr(e)[:1500]))
            swift(close=True)
    swift.close()
    return wrong, seen


def main():
    what, *rest = sys.argv[1:] or [""]
    runs = int(rest[0]) if rest else None
    if what == "build":
        drivers.build()
        return
    if what == "verdicts":
        wrong, seen = verdicts(runs or 100_000)
    elif what == "receive":
        wrong, seen = runs_of(receive_run, runs or 300)
    elif what == "together":
        wrong, seen = runs_of(together_run, runs or 30)
    elif what == "large":
        wrong, seen = runs_of(large_run, runs or 5)
    else:
        sys.exit(__doc__)
    print(dict(seen))
    for w in wrong[:10]:
        print(*w)
    sys.exit("%d differences" % len(wrong) if wrong else 0)


if __name__ == "__main__":
    main()
