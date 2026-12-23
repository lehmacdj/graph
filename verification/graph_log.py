"""The specification's operations, merge and receiving, as one small model.

It was written from docs/storage-sync-next/ (operations.md,
merge-semantics.md, unknown-and-invalid-operations.md,
writing-and-applying-changes.md and identifiers-and-clocks.md), and not from
either program. stores/compare.py holds both programs to it. It favours short
code over speed and memory, so it reads large operations whole.
"""

import hashlib
import re
import struct
from collections import Counter

ITEM_CAP = 4 * 1024 * 1024 - 64 * 1024
DEPTH = 16
MAX_DRIFT = 60_000
INT63, COUNTERS = 2 ** 63, 2 ** 32
ORIGIN = "0" * 12


class Malformed(Exception):
    """Not deterministic CBOR"""


class Wrong(Exception):
    """A known field breaks a rule."""


# CBOR. A map is a Map, a tagged item a Tagged, and other simple values and
# floats are Other, which no known field has.

class Map(dict):
    """By the encodings of the keys, since a key can be any item"""
    def field(self, n):
        return self.get(head(0, n))


class Tagged(tuple):
    pass


class Other(bytes):
    pass


NULL, TRUE = Other([0xf6]), Other([0xf5])


def head(major, n):
    for info, size, limit in ((24, "B", 2 ** 8), (25, "H", 2 ** 16),
                              (26, "I", 2 ** 32), (27, "Q", 2 ** 64)):
        if n < 24:
            return bytes([major << 5 | n])
        if n < limit:
            return bytes([major << 5 | info]) + struct.pack(">" + size, n)
    raise ValueError(n)


def encode(v):
    if isinstance(v, Other):
        return bytes(v)
    if isinstance(v, int):
        return head(0, v) if v >= 0 else head(1, -1 - v)
    if isinstance(v, bytes):
        return head(2, len(v)) + v
    if isinstance(v, str):
        return head(3, len(v.encode())) + v.encode()
    if isinstance(v, Tagged):
        return head(6, v[0]) + encode(v[1])
    if isinstance(v, (list, tuple)):
        return head(4, len(v)) + b"".join(map(encode, v))
    fields = v.items() if isinstance(v, Map) else (
        (encode(k), x) for k, x in v.items())
    return head(5, len(v)) + b"".join(k + encode(x) for k, x in sorted(
        fields, key=lambda f: f[0]))


def decode(data):
    value, end = item(data, 0, 1)
    if end != len(data):
        raise Malformed("bytes after the end")
    return value


def item(data, at, depth):
    if at >= len(data):
        raise Malformed("it ends early")
    major, info = data[at] >> 5, data[at] & 31
    start, at, n = at, at + 1, info
    if info >= 24:
        if info > 27:
            raise Malformed("indefinite or reserved length")
        size = 1 << info - 24
        raw = data[at:at + size]
        if len(raw) < size:
            raise Malformed("it ends early")
        n, at = int.from_bytes(raw, "big"), at + size
    if major == 7:
        return simple(data[start:at], info, n), at
    if data[start:at] != head(major, n):
        raise Malformed("not the shortest form")
    if major < 2:
        return (n if major == 0 else -1 - n), at
    if major < 4:
        if at + n > len(data):
            raise Malformed("it ends early")
        raw = data[at:at + n]
        try:
            return (raw if major == 2 else raw.decode()), at + n
        except UnicodeDecodeError:
            raise Malformed("not UTF-8")
    if depth > DEPTH:
        raise Malformed("too deep")
    if major == 6:
        value, at = item(data, at, depth + 1)
        return Tagged((n, value)), at
    if major == 4:
        values = []
        for _ in range(n):
            value, at = item(data, at, depth + 1)
            values.append(value)
        return values, at
    result, last = Map(), b""
    for _ in range(n):
        end = item(data, at, depth + 1)[1]
        key, at = data[at:end], end
        if key <= last:
            raise Malformed("keys out of order")
        result[key], at = item(data, at, depth + 1)
        last = key
    return result, at


def simple(raw, info, n):
    if info == 24 and n < 32:
        raise Malformed("a simple value in two bytes")
    # bits of the mantissa and of the exponent
    shapes = {25: (10, 5), 26: (23, 8), 27: (52, 11)}
    if info in (26, 27):
        (long, wide), (short, _) = shapes[info], shapes[info - 1]
        mantissa, exponent = n % 2 ** long, n >> long & 2 ** wide - 1
        if exponent == 2 ** wide - 1 and mantissa:
            fits = mantissa % 2 ** (long - short) == 0
        else:
            value, = struct.unpack(">f" if info == 26 else ">d", raw[1:])
            code = ">e" if info == 26 else ">f"
            try:
                fits = struct.unpack(code, struct.pack(code, value))[0] == \
                    value
            except OverflowError:
                fits = False
        if fits:
            raise Malformed("a shorter float")
    return Other(raw)


# Operations

def uint(v, limit=INT63):
    if type(v) is not int or not 0 <= v < limit:
        raise Wrong("not an unsigned integer in range")
    return v


def wall(v):
    if type(v) is not int or not -INT63 <= v < INT63:
        raise Wrong("not a wall time")
    return v


def time(v):
    if type(v) is not list or len(v) != 2:
        raise Wrong("not a time")
    return wall(v[0]), uint(v[1], COUNTERS)


def nid(v):
    if type(v) is not str or not re.fullmatch("[0-9A-Za-z]{12}", v):
        raise Wrong("not a node id")
    return v


def raw_bytes(v, size=None):
    if type(v) is not bytes or size is not None and len(v) != size:
        raise Wrong("not bytes of that size")
    return v


def tags(v):
    if type(v) is not list:
        raise Wrong("not a list of tags")
    found = []
    for t in v:
        if type(t) is not list or len(t) != 3:
            raise Wrong("not a tag")
        found.append((raw_bytes(t[0], 16), uint(t[1]), uint(t[2])))
    if any(a >= b for a, b in zip(found, found[1:])):
        raise Wrong("tags out of order")
    return found


# The keys of each kind of action
KEYS = {1: {0, 1, 2, 3}, 2: {0, 1, 2, 3, 4}, 3: {0, 1, 5, 6}, 4: {0, 1, 4},
        5: {0, 1, 2, 3, 4, 5}}


def unknown(fields, known):
    return any(k not in {head(0, n) for n in known} for k in fields)


def classify(data, cap=ITEM_CAP):
    """("valid", id, operation), ("waits", id, reason), ("invalid", id,
    None) or ("no-identity", None, None)"""
    nothing = "no-identity", None, None
    try:
        fields = decode(data)
        if type(fields) is not Map:
            return nothing
        for k, v in fields.items() if len(data) > cap else ():
            parts = v if type(v) is list else [v]
            if len(k) > cap or any(len(encode(p)) > cap for p in parts):
                return nothing
        version = uint(fields.field(0), 2 ** 64)
        name = raw_bytes(fields.field(1), 16), uint(fields.field(2))
        if name[1] < 1:
            return nothing
    except (Malformed, Wrong):
        return nothing
    if version != 1:
        return "waits", name, "unknown format version %d" % version
    listed = fields.field(5)
    actions = [a for a in listed if type(a) is Map] \
        if type(listed) is list else []
    waits = unknown(fields, range(7))
    for a in actions:
        kind = a.field(0)
        if type(kind) is int and 0 <= kind < INT63:
            waits |= kind not in KEYS or unknown(a, KEYS[kind])
        else:
            waits |= unknown(a, set().union(*KEYS.values()))
    if waits:
        return "waits", name, "unknown kind or key"
    try:
        stamp = wall(fields.field(3)), uint(fields.field(4), COUNTERS)
        flag = fields.field(6)
        if flag is not None and (type(flag) is not Other or flag != TRUE):
            raise Wrong("an import flag that isn't true")
        if type(listed) is not list or len(actions) != len(listed):
            raise Wrong("actions that aren't maps")
        done = [action(a) for a in actions]
    except Wrong:
        return "invalid", name, None
    return "valid", name, (stamp, flag is not None, done)


def action(a):
    kind = uint(a.field(0))
    if kind in (1, 2):
        edge = tuple(nid(a.field(n)) for n in (1, 2, 3))
        return (kind, edge) if kind == 1 else (kind, edge, tags(a.field(4)))
    node = nid(a.field(1))
    if kind == 3:
        created = a.field(5)
        if a.field(6) is not None:
            wall(a.field(6))
        return kind, node, None if created is None else time(created)
    if kind == 4:
        return kind, node, tags(a.field(4))
    digest, size, inline = a.field(2), a.field(3), a.field(4)
    if type(digest) is Other and digest == NULL:
        if size is not None or inline is not None:
            raise Wrong("a deletion with a size or content")
        content = None, None, None
    else:
        raw_bytes(digest, 32)
        uint(size)
        if inline is not None and (
                len(raw_bytes(inline)) != size or
                hashlib.sha256(inline).digest() != digest):
            raise Wrong("another content")
        content = digest, size, inline
    return kind, node, content, tags(a.field(5))


# Merge semantics

def first(*times):
    return min((t for t in times if t is not None), default=None)


def last(*times):
    return max((t for t in times if t is not None), default=None)


class State:
    def __init__(self):
        self.edges, self.nodes, self.data = {}, {}, {}
        self.dead, self.times = set(), {}

    def apply(self, name, operation):
        stamp, imported, actions = operation
        for index, one in enumerate(actions):
            self.apply_one((*name, index), one, stamp, imported)

    def apply_one(self, tag, one, stamp, imported):
        kind, thing, *rest = one
        given = None if imported else stamp
        for t in rest[-1] if kind in (2, 4, 5) else ():
            self.dead.add(t)
            for live in (self.edges, self.nodes, self.data):
                live.pop(t, None)
        created, modified = None, given
        if kind == 3:
            created = min(rest[0], stamp) if rest[0] else given
            modified = last(created, given)
        for n in {thing[0], thing[2]} if kind < 3 else {thing}:
            old = self.times.get(n, (None, None))
            self.times[n] = first(old[0], created), last(old[1], modified)
        if tag not in self.dead:
            if kind == 1:
                self.edges[tag] = thing
            elif kind == 3:
                self.nodes[tag] = thing
            elif kind == 5:
                self.data[tag] = thing, *rest[0], *stamp

    def exists(self, n):
        return n == ORIGIN or n in self.nodes.values() or \
            any(n in e for e in self.edges.values()) or \
            any(d[0] == n and d[1] for d in self.data.values())

    def versions(self, n):
        return {t: d for t, d in self.data.items() if d[0] == n}


# The clock

def carried(w, counter):
    return (w, counter) if counter < COUNTERS else (w + 1, 0)


def local_event(clock, now):
    return (now, 0) if now > clock[0] else carried(clock[0], clock[1] + 1)


def received(clock, stamp, now, drift=MAX_DRIFT):
    """None if the change has to wait"""
    if stamp[0] > now + drift and stamp > clock:
        return None
    return max((now, 0), carried(clock[0], clock[1] + 1),
               carried(stamp[0], stamp[1] + 1))


class Store:
    """What a device's database holds. Heads limit what others announced."""

    def __init__(self, own, full=True):
        self.own, self.full = own, full
        self.state, self.clock, self.vector = State(), (0, 0), {}
        self.log, self.waiting, self.heads = {}, {}, {}
        self.invalid = 0

    def receive(self, data, now):
        """Returns whether it applied."""
        verdict, name, more = classify(data)
        dev, seq = name
        if seq <= self.vector.get(dev, 0):
            self.waiting.pop(name, None)
            return False
        reason = None
        if verdict == "waits":
            reason = more
        elif seq != self.vector.get(dev, 0) + 1 or \
                seq > self.heads.get(dev, 0):
            reason = "gap"
        elif verdict == "valid":
            clock = received(self.clock, more[0], now)
            if clock:
                self.clock = clock
                self.state.apply(name, more)
            else:
                reason = "clock drift"
        else:
            self.invalid += 1
        if reason:
            self.waiting[name] = data, reason
            return False
        self.waiting.pop(name, None)
        self.vector[dev] = seq
        if self.full:
            self.log[name] = data
        return True

    def retry(self, now):
        for dev in sorted({d for d, _ in self.waiting}):
            while True:
                name = dev, self.vector.get(dev, 0) + 1
                if name not in self.waiting or \
                        not self.receive(self.waiting[name][0], now):
                    break
            for d, s in list(self.waiting):
                if d == dev and s <= self.vector.get(dev, 0):
                    del self.waiting[d, s]

    def wrote(self, data, now):
        """Applies an own change, after checking what the format and the
        clock leave no choice about."""
        verdict, name, operation = classify(data)
        assert verdict == "valid", (verdict, data.hex())
        assert name == (self.own, self.vector.get(self.own, 0) + 1), name
        assert operation[2], "an empty change"
        self.clock = local_event(self.clock, now)
        assert operation[0] == self.clock, (operation[0], self.clock)
        self.state.apply(name, operation)
        self.vector[self.own], self.log[name] = name[1], data


# Databases

def stored(db, table):
    """{(device, seq): (bytes, wall, counter)}"""
    found = {}
    for dev, seq, w, c, length, data in db.execute(
            "SELECT device, seq, hlc_wall, hlc_counter, length, bytes "
            "FROM " + table).fetchall():
        rows = db.execute(
            "SELECT n, bytes FROM %s_chunk WHERE device = ? AND seq = ? "
            "ORDER BY n" % table, (dev, seq)).fetchall()
        assert (data is None) == bool(rows), "chunks beside bytes"
        assert [n for n, _ in rows] == list(range(len(rows))), rows
        assert all(len(b) <= ITEM_CAP for _, b in rows)
        data = b"".join(b for _, b in rows) if data is None else data
        assert len(data) == length, "another length"
        found[dev, seq] = data, w, c
    return found


def tables(db):
    """The tables that a log gives"""
    def keyed(sql):
        return {tuple(r[:3]): tuple(r[3:]) for r in db.execute(sql)}
    return {
        "edge": keyed("SELECT device, seq, idx, s, l, o FROM edge"),
        "node": keyed("SELECT device, seq, idx, n FROM node"),
        "data": keyed("SELECT device, seq, idx, n, hash, size, inline, "
                      "hlc_wall, hlc_counter FROM data"),
        "tombstone": set(db.execute("SELECT device, seq, idx "
                                    "FROM tombstone")),
        "node_time": {r[0]: r[1:] for r in db.execute(
            "SELECT * FROM node_time")},
        "version_vector": dict(db.execute("SELECT * FROM version_vector"))}


def expected_tables(state, vector):
    none = (None, None)
    return {
        "edge": state.edges,
        "node": {t: (n,) for t, n in state.nodes.items()},
        "data": state.data, "tombstone": state.dead,
        "node_time": {n: (*(a or none), *(b or none))
                      for n, (a, b) in state.times.items()},
        "version_vector": vector}


def differences(found, wanted):
    """What the two dicts of tables don't share, by table"""
    for name in wanted:
        a, b = found[name], wanted[name]
        if a != b:
            pairs = [set(x.items()) if type(x) is dict else x for x in (a, b)]
            yield "%s: only found %s, only expected %s" % (
                name, sorted(pairs[0] - pairs[1], key=repr)[:4],
                sorted(pairs[1] - pairs[0], key=repr)[:4])


def from_log(db):
    """The state that a complete log gives, and its version vector. Checks
    the log's own columns."""
    state, log = State(), stored(db, "op")
    vector = dict(db.execute("SELECT * FROM version_vector"))
    for name, (data, w, c) in sorted(log.items()):
        verdict, own, operation = classify(data)
        assert own == name, "stored under another name"
        stamp = operation[0] if verdict == "valid" else (None, None)
        assert (w, c) == stamp, "other clock columns"
        if verdict == "valid" and name[1] <= vector.get(name[0], 0):
            state.apply(name, operation)
    for dev, end in vector.items():
        assert all((dev, s) in log for s in range(1, end + 1)), "a gap"
    return state, vector


def check_database(db):
    """Whether the tables of a database with a complete log are what the log
    gives. Returns what differs."""
    return list(differences(tables(db), expected_tables(*from_log(db))))


def shape(name, actions):
    """The actions of a change whatever their order, with what the change
    itself made in place of its own tags"""
    def one(i):
        kind, thing, *rest = actions[i]
        if kind in (2, 4, 5):
            rest[-1] = tuple(sorted(
                (one(t[2]) if t[:2] == name and t[2] < i else t
                 for t in rest[-1]), key=repr))
        return (kind, thing, *rest)
    return Counter(repr(one(i)) for i in range(len(actions)))
