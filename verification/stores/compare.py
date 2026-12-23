#!/usr/bin/env python3
"""GraphLogStore and ge against one model, and against each other.

  compare.py build             builds the drivers
  compare.py verdicts [n]      what random and damaged operations are
  compare.py receive [n]       GraphLogStore gets other devices' changes in
                               any order, and edits, sometimes with ge;
                               ge's code replays them
  compare.py together [n]      ge and GraphLogStore edit one graph, each on
                               its own device, and exchange their changes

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
from collections import Counter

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


def write(name, stamp, actions, imported=False, **more):
    """The bytes of an operation"""
    fields = {0: 1, 1: name[0], 2: name[1], 3: stamp[0], 4: stamp[1],
              5: actions, **({6: g.TRUE} if imported else {}), **more}
    return g.encode(fields)


def some_tags(rng, tags):
    """Mostly tags that exist, and sorted as they must be"""
    chosen = rng.sample(tags, min(len(tags), rng.choice((0, 1, 1, 2, 6))))
    if rng.random() < 0.1:
        chosen.append((rng.choice(tags)[0] if tags else device(rng),
                       rng.choice((0, 1, 999, 2 ** 63 - 1)),
                       rng.randrange(3)))
    return [list(t) for t in sorted(set(chosen))]


def some_action(rng, tags, stamp):
    kind = rng.choice((1, 1, 1, 2, 3, 3, 4, 5, 5))
    node = rng.choice(NODES)
    if kind < 3:
        a = {0: kind, 1: node, 2: rng.choice(NODES), 3: rng.choice(NODES)}
        return a if kind == 1 else {**a, 4: some_tags(rng, tags)}
    if kind == 3:
        when = [rng.choice((-2 ** 63, -5, 0, stamp[0] - 9, stamp[0],
                            stamp[0] + 9, 2 ** 63 - 1)),
                rng.choice((0, 1, 2 ** 32 - 1))]
        return {0: 3, 1: node, **({5: when} if rng.random() < 0.5 else {}),
                **({6: when[0]} if rng.random() < 0.3 else {})}
    if kind == 4:
        return {0: 4, 1: node, 4: some_tags(rng, tags)}
    if rng.random() < 0.3:
        content = {2: g.NULL}
    else:
        text = rng.choice((b"", b"a", b"b", bytes([255])))
        content = {2: g.hashlib.sha256(text).digest(), 3: len(text),
                   **({4: text} if rng.random() < 0.8 else {})}
    return {0: 5, 1: node, **content, 5: some_tags(rng, tags)}


ODD = [0, 1, 2, 23, 24, 2 ** 32 - 1, 2 ** 32, 2 ** 63 - 1, 2 ** 63,
       2 ** 64 - 1, -1, -2 ** 63, -2 ** 63 - 1, -2 ** 64, b"", b"x" * 16,
       b"x" * 32, "", "0" * 12, "0" * 11, "-" * 12, [], [[]], {}, g.NULL,
       g.TRUE, g.Other([0xf4]), g.Other([0xf7]), g.Other([0xf9, 0x7e, 0]),
       g.Tagged((2, b"x")), {0: 0}, [0, 0], [[b"x" * 16, 0, 0]]]


def mutate(rng, value, depth=0):
    """Changes something somewhere in a value"""
    if isinstance(value, dict) and value and rng.random() < 0.85:
        value = dict(value)
        key = rng.choice(list(value))
        choice = rng.random()
        if choice < 0.12:
            del value[key]
        elif choice < 0.24:
            value[rng.choice((*range(8), 23, 24, 2 ** 63, -1, "k", b""))] = \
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


def odd_operation(rng):
    dev = device(rng)
    tags = [(dev, s, i) for s in range(1, 4) for i in range(2)]
    fields = {0: 1, 1: dev, 2: rng.randrange(1, 9), 3: NOW, 4: 0,
              5: [some_action(rng, tags, (NOW, 0))
                  for _ in range(rng.randrange(4))]}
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
        found = zip(operations, [g.classify(o)[0] for o in operations],
                    swift.verdicts(operations),
                    drivers.haskell_verdicts(operations), strict=True)
        for data, model, mine, ges in found:
            seen[model] += 1
            if not model == mine == ges:
                wrong.append((model, mine, ges, data.hex()))
    swift.close()
    return wrong, seen


# Receiving

class Writer:
    """Another device, whose operations are made here"""

    def __init__(self, rng):
        self.id, self.log, self.wall = device(rng), [], NOW - 1000
        self.sent = 0

    def write(self, rng, tags, now):
        self.wall += rng.choice((0, 1, 500, 500, 70_000))
        if rng.random() < 0.1:
            self.wall = now + g.MAX_DRIFT + rng.choice((0, 0, 1))
        if rng.random() < 0.05:
            self.wall += rng.choice((-10_000, 400_000))
        name = self.id, len(self.log) + 1
        stamp = self.wall, rng.choice((0, 1, 2 ** 32 - 2, 2 ** 32 - 1))
        actions = []
        for i in range(rng.randrange(5)):
            known = tags + [(*name, j) for j in range(i + 1)]
            actions.append(some_action(rng, known, stamp))
            tags.append((*name, i))
        fields = {0: 1, 1: name[0], 2: name[1], 3: stamp[0], 4: stamp[1],
                  5: actions, **({6: g.TRUE} if rng.random() < 0.2 else {})}
        odd = rng.random()
        if odd < 0.05:
            changed = mutate(rng, {k: fields[k] for k in fields if k > 2})
            fields = {**{k: fields[k] for k in (0, 1, 2)}, **{
                k: v for k, v in changed.items()}} \
                if isinstance(changed, dict) else fields
        elif odd < 0.055:
            fields[0] = 2
        data = g.encode(fields)
        if g.classify(data)[1] != name:
            data = write(name, stamp, actions)
        self.log.append(data)


def own_edits(rng):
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
    return edits


def expected_change(store, name, stamp, imported, edits):
    """The actions that merge-semantics.md has a writer write"""
    state, done = copy.deepcopy(store.state), []

    def act(*a):
        # One action at a time, with its place in the change
        state.apply_one((*name, len(done)), a, stamp, imported)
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
            if e["kind"] == "set":
                text = e["text"].encode()
                content = g.hashlib.sha256(text).digest(), len(text), text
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


def compare_store(path, store):
    """Every table that receiving and writing decide"""
    db = connect(path)
    try:
        problems = list(g.differences(
            g.tables(db), g.expected_tables(store.state, store.vector)))
        rows = {n: (d, r) for n, (d, _, _) in g.stored(db, "deferred").items()
                for r, in db.execute(
                    "SELECT reason FROM deferred WHERE device = ? AND "
                    "seq = ?", n)}
        log = {n: d for n, (d, _, _) in g.stored(db, "op").items()}
        meta = dict(db.execute("SELECT * FROM meta"))
        invalid = db.execute("SELECT value FROM sync_state "
                             "WHERE key = 'invalid_ops'").fetchone() or (0,)
        problems += g.differences(
            {"deferred": rows, "op": log}, {
                "deferred": store.waiting,
                "op": store.log if store.full else {
                    k: v for k, v in store.log.items() if k[0] == store.own}})
        for what, a, b in (
                ("clock", (meta["hlc_wall"], meta["hlc_counter"]),
                 store.clock),
                ("next_seq", meta["next_seq"],
                 store.vector.get(store.own, 0) + 1),
                ("invalid_ops", invalid[0], store.invalid)):
            if a != b:
                problems.append("%s: %s, not %s" % (what, a, b))
        return problems
    finally:
        db.close()


def receive_run(swift, program, seed, scratch, seen):
    rng = random.Random(seed)
    full, now, shared = rng.random() < 0.7, NOW, rng.random() < 0.2
    path = scratch / ("receive-%d" % seed)
    swift(seed, open=str(path), create=True, mode="synced", now=now,
          graph=GRAPH.hex(), fullLog=full, thisMachine=shared,
          **({"itemCap": 200} if rng.random() < 0.5 else {}))
    file = path / "graph.sqlite3"
    db = connect(file)
    own = dict(db.execute("SELECT * FROM meta"))["device_id"]
    db.close()
    store = g.Store(own, full)
    writers = [Writer(rng) for _ in range(rng.randint(1, 3))]
    tags = []
    for _ in range(rng.randint(5, 60)):
        now += rng.choice((0, 0, 1, 300, 5_000, -2_000))
        if rng.random() < 0.02:
            now += rng.choice((-100_000, 500_000))
        what = rng.random()
        w = rng.choice(writers)
        if what < 0.4:
            w.write(rng, tags, now)
        elif what < 0.75 and w.log:
            start = rng.randrange(len(w.log)) if rng.random() < 0.4 else \
                min(store.vector.get(w.id, 0), len(w.log) - 1)
            end = rng.randint(start + 1, len(w.log))
            head = rng.randint(end, len(w.log)) if rng.random() < 0.8 else \
                rng.randint(0, len(w.log))
            store.heads[w.id] = head
            swift(seed, now=now, receive=w.id.hex(), start=start + 1,
                  operations=[o.hex() for o in w.log[start:end]], head=head)
            for data in w.log[start:end]:
                store.receive(data, now)
            seen["received"] += end - start
        elif what < 0.85:
            swift(seed, now=now, retry=True)
            store.retry(now)
        elif shared and what < 0.9:
            # ge's changes, by the real clock, beside waiting ones
            command = ge_command(rng, NODES)
            drivers.ge(program, str(path), command)
            db = connect(file)
            log = g.stored(db, "op")
            db.close()
            while (own, store.vector.get(own, 0) + 1) in log:
                name = own, store.vector.get(own, 0) + 1
                verdict, _, operation = g.classify(log[name][0])
                assert verdict == "valid" and operation[0] > store.clock, (
                    command, verdict)
                store.clock = operation[0]
                store.state.apply(name, operation)
                store.vector[own], store.log[name] = name[1], log[name][0]
                seen["changes by ge"] += 1
        else:
            edits, imported = own_edits(rng), rng.random() < 0.1
            name = own, store.vector.get(own, 0) + 1
            stamp = g.local_event(store.clock, now)
            wanted = expected_change(store, name, stamp, imported, edits)
            swift(seed, now=now, edit=edits, isImport=imported)
            db = connect(file)
            data = g.stored(db, "op").get(name, (None,))[0]
            db.close()
            assert bool(data) == bool(wanted), ("written", edits, wanted)
            if data:
                _, _, (_, flag, actions) = g.classify(data)
                assert flag == imported
                a, b = g.shape(name, actions), g.shape(name, wanted)
                assert a == b, ("wrote", a - b, "not", b - a, edits)
                store.wrote(data, now)
                tags += [(*name, i) for i in range(len(actions))]
                seen["own changes"] += 1
        problems = compare_store(file, store)
        assert not problems, problems
    seen["waiting at the end"] += len(store.waiting)
    seen["invalid"] += store.invalid
    if full:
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
              graph=GRAPH.hex(), now=now_ms(), thisMachine=True)
        self.id = self.meta("device_id")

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
        """Runs one edit and checks the change that it wrote."""
        state, vector = self.ask(g.from_log)
        clock = self.clock()
        make()
        problems = self.ask(g.check_database)
        assert not problems, (what, problems)
        assert self.meta("device_id") == self.id, (what, "took a new id")
        log = self.ask(lambda db: g.stored(db, "op"))
        last = max((s for d, s in log if d == self.id), default=0)
        assert last + 1 == self.meta("next_seq"), what
        for seq in range(vector.get(self.id, 0) + 1, last + 1):
            verdict, name, operation = g.classify(log[self.id, seq][0])
            assert verdict == "valid", (what, verdict)
            assert operation[0] > clock, (what, "an older time")
            clock = operation[0]
            # The Swift edits are several in one change, and receive_run
            # knows exactly what they should write.
            if what.startswith("ge"):
                assert not (found := list(careless(state, name, operation))), (
                    what, found)
            state.apply(name, operation)
            seen["changes"] += 1
        assert self.clock() == clock, (what, "another clock")

    def send(self, other, rng):
        """The other device gets the changes made here, or some of them."""
        log = self.ask(lambda db: g.stored(db, "op"))
        mine = [log[self.id, s][0] for s in range(
            1, 1 + max((s for d, s in log if d == self.id), default=0))]
        v = other.ask(lambda db: dict(db.execute(
            "SELECT * FROM version_vector"))).get(self.id, 0)
        if v == len(mine):
            return
        end = len(mine) if rng is None else rng.randint(v + 1, len(mine))
        self.swift(other.label, receive=self.id.hex(), start=v + 1,
                   operations=[o.hex() for o in mine[v:end]],
                   head=end, now=now_ms())
        problems = other.ask(g.check_database)
        assert not problems, ("after receiving", problems)

    def ge(self, command):
        return drivers.ge(self.program, self.path, command)


def now_ms():
    return time.time_ns() // 1_000_000


def careless(state, name, operation):
    """What merge-semantics.md asks of writers, and this change doesn't do"""
    before = copy.deepcopy(state)
    added = set()
    for i, one in enumerate(operation[2]):
        kind, thing, *rest = one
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
        state.apply_one((*name, i), one, *operation[:2])
    removed = {e for e in before.edges.values()
               if any(before.edges[t] == e for t in state.dead
                      if t in before.edges)}
    if removed & added & set(before.edges.values()):
        yield "removes an edge and adds it again"
    for n in {o[1] for o in operation[2] if o[0] == 5}:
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
        state, vector = side.ask(g.from_log)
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
            if not done and side.ask(g.from_log)[1] != vector:
                assert "added system nodes" in output and side.ask(
                    g.from_log)[1][side.id] == vector.get(side.id, 0) + 1, (
                    command, "refused, and wrote a change", output)
                seen["system nodes before a refusal"] += 1
            if "bug" in output or "SQL" in output:
                raise AssertionError(command, output)
        else:
            edits = own_edits(rng)
            for e in edits:
                e["nodes"] = [rng.choice(own) for _ in e["nodes"]]
            side.edit("Swift %s" % sorted({e["kind"] for e in edits}),
                      lambda: swift(side.label, edit=edits, now=now_ms()),
                      seen)
    for side, other in (sides, sides[::-1]):
        side.send(other, None)
    one, two = (s.ask(g.tables) for s in sides)
    problems = list(g.differences(one, two))
    assert not problems, ("the devices differ", problems)
    nodes = sorted({x for e in one["edge"].values() for x in (e[0], e[2])})
    for n in rng.sample(nodes, min(4, len(nodes))):
        a, b = (s.ge("at @%s ls" % n) for s in sides)
        assert a == b, ("ls of", n, a, b)
        seen["listings"] += 1
    for side in sides:
        before = side.ask(g.tables)
        db = connect(side.file)  # Only a local graph rebuilds yet.
        with db:
            db.execute("UPDATE meta SET value = 'local' WHERE key = 'mode'")
        db.close()
        side.swift(side.label, rebuild=True, now=now_ms())
        problems = list(g.differences(side.ask(g.tables), before))
        assert not problems, ("a rebuild", problems)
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
    else:
        sys.exit(__doc__)
    print(dict(seen))
    for w in wrong[:10]:
        print(*w)
    sys.exit("%d differences" % len(wrong) if wrong else 0)


if __name__ == "__main__":
    main()
