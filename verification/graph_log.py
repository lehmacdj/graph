"""The specification's changes, merge and receiving, as one small model.

It was written from docs/storage-sync-next/ (operations.md,
merge-semantics.md, unknown-and-invalid-operations.md,
writing-and-applying-changes.md, identifiers-and-clocks.md and
local-database.md), and not from either program. stores/compare.py holds
both programs to it. It favours short code over speed and memory, so it
reads large changes whole.
"""

import hashlib
import re
import struct
from collections import Counter, namedtuple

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


# Changes. A tag is (change id, index), and in a list of its own change the
# index alone.

Change = namedtuple("Change", "device previous stamp imported actions")


def sha(data):
    return hashlib.sha256(data).digest()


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


def tags(v, index):
    """The tags of a list in the action with this index"""
    if type(v) is not list:
        raise Wrong("not a list of tags")
    found = []
    for t in v:
        if type(t) is int:
            found.append(uint(t, index))
        elif type(t) is list and len(t) == 2:
            found.append((raw_bytes(t[0], 16), uint(t[1])))
        else:
            raise Wrong("not a tag")
    encoded = [encode(t) for t in v]
    if any(a >= b for a, b in zip(encoded, encoded[1:])):
        raise Wrong("tags out of order")
    return found


# The keys of each kind of action
KEYS = {1: {0, 1, 2, 3}, 2: {0, 1, 2, 3, 4}, 3: {0, 1, 5, 6}, 4: {0, 1, 4},
        5: {0, 1, 2, 3, 4, 5}}


def unknown(fields, known):
    return any(k not in {head(0, n) for n in known} for k in fields)


def change_id(fields):
    hashed = hashlib.sha256()
    for a in fields.field(5):
        if type(a) is Map and type(a.field(0)) is int and a.field(0) == 5 \
                and type(a.field(4)) is bytes:
            a = Map({**a, head(0, 4): sha(a.field(4))})
        hashed.update(encode(a))
    return sha(encode(Map({**fields, head(0, 5): hashed.digest()})))[:16]


def classify(data, cap=ITEM_CAP):
    """("valid", id, change), ("waits", id, None), ("invalid", id, its device
    if it has one) or ("no-id", None, None)"""
    nothing = "no-id", None, None
    try:
        fields = decode(data)
        if type(fields) is not Map:
            return nothing
        for k, v in fields.items() if len(data) > cap else ():
            parts = v if type(v) is list else [v]
            if len(k) > cap or any(len(encode(p)) > cap for p in parts):
                return nothing
        version = uint(fields.field(0))
        raw_bytes(fields.field(7), 8)
        if type(fields.field(5)) is not list:
            return nothing
    except (Malformed, Wrong):
        return nothing
    name = change_id(fields)
    waits = version != 1 or unknown(fields, range(10))
    for a in fields.field(5):
        kind = a.field(0) if type(a) is Map else None
        if type(kind) is int and 0 <= kind < INT63:
            waits |= kind not in KEYS or unknown(a, KEYS[kind])
        elif type(a) is Map:
            waits |= unknown(a, set().union(*KEYS.values()))
    if waits:
        return "waits", name, None
    device, previous, flag = (fields.field(n) for n in (1, 2, 6))
    try:
        raw_bytes(device, 16)
    except Wrong:
        return "invalid", name, None
    try:
        if previous is not None:
            raw_bytes(previous, 16)
        stamp = wall(fields.field(3)), uint(fields.field(4), COUNTERS)
        if flag is not None and (type(flag) is not Other or flag != TRUE):
            raise Wrong("an import flag that isn't true")
        if type(fields.field(8)) is not str:
            raise Wrong("a program that isn't a text")
        zone = fields.field(9)
        if type(zone) is not int or not -1440 < zone < 1440:
            raise Wrong("not a zone")
        done = [action(a, i) for i, a in enumerate(fields.field(5))]
    except Wrong:
        return "invalid", name, device
    return "valid", name, Change(
        device, previous, stamp, flag is not None, done)


def action(a, index):
    if type(a) is not Map:
        raise Wrong("an action that isn't a map")
    kind = uint(a.field(0))
    if kind in (1, 2):
        edge = tuple(nid(a.field(n)) for n in (1, 2, 3))
        return (kind, edge) if kind == 1 else (
            kind, edge, tags(a.field(4), index))
    node = nid(a.field(1))
    if kind == 3:
        created = a.field(5)
        if a.field(6) is not None:
            wall(a.field(6))
        return kind, node, None if created is None else time(created)
    if kind == 4:
        return kind, node, tags(a.field(4), index)
    digest, size, inline = a.field(2), a.field(3), a.field(4)
    if type(digest) is Other and digest == NULL:
        if size is not None or inline is not None:
            raise Wrong("a deletion with a size or content")
        content = None, None, None
    else:
        raw_bytes(digest, 32)
        uint(size)
        if inline is not None and (
                len(raw_bytes(inline)) != size or sha(inline) != digest):
            raise Wrong("another content")
        content = digest, size, inline
    return kind, node, content, tags(a.field(5), index)


def resolved(name, one):
    """An action of the change with this id, with every tag in full"""
    if one[0] not in (2, 4, 5):
        return one
    return *one[:-1], [t if type(t) is tuple else (name, t) for t in one[-1]]


# Merge semantics

def first(*times):
    return min((t for t in times if t is not None), default=None)


def last(*times):
    return max((t for t in times if t is not None), default=None)


class State:
    """What applied changes amount to. dead has every tag that one killed,
    and tombstones() those that a database has to remember."""

    def __init__(self):
        self.edges, self.nodes, self.data = {}, {}, {}
        self.dead, self.times = set(), {}

    def apply(self, name, change):
        for index, one in enumerate(change.actions):
            self.apply_one((name, index), one, change.stamp, change.imported)

    def apply_one(self, tag, one, stamp, imported):
        kind, thing, *rest = resolved(tag[0], one)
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
                self.data[tag] = thing, *rest[0]

    def tombstones(self, settled):
        return {t for t in self.dead if t[0] not in settled}

    def exists(self, n):
        return n == ORIGIN or n in self.nodes.values() or \
            any(n in e for e in self.edges.values()) or \
            any(d[0] == n and d[1] for d in self.data.values())

    def versions(self, n):
        return {t: d for t, d in self.data.items() if d[0] == n}


# The clock

def far_ahead(stamp, now):
    return stamp[0] > now + MAX_DRIFT


def after(stamp):
    """None at the end of the range"""
    w, counter = stamp
    if counter + 1 < COUNTERS:
        return w, counter + 1
    return (w + 1, 0) if w + 1 < INT63 else None


def local_event(clock, now):
    """None if the edit is refused"""
    if far_ahead(clock, now) or now > clock[0]:
        return now, 0
    return after(clock)


def received(clock, stamp, now):
    return last((now, 0), *(
        after(t) for t in (clock, stamp) if not far_ahead(t, now)))


# The states of a change in a database
NAMED, PENDING, WAITING, APPLIED, INVALID = range(5)
Row = namedtuple("Row", "state not_sent previous device wall counter data")
NAMED_ROW = Row(NAMED, 0, *[None] * 5)


def row(state, not_sent, data, more):
    """The row of a change with these bytes, of which classify gave more"""
    if state in (PENDING, APPLIED):
        return Row(state, not_sent, more.previous, more.device, *more.stamp,
                   data)
    return Row(state, not_sent, None, more, None, None, data)


def named_by(change):
    """The other changes that an applied change names"""
    return {t[0] for a in change.actions if a[0] in (2, 4, 5)
            for t in a[-1] if type(t) is tuple}


class Store:
    """What a device's database holds"""

    def __init__(self, own):
        self.own, self.clock, self.previous = own, (0, 0), None
        self.state, self.log = State(), {}

    def name(self, names):
        for n in names:
            self.log.setdefault(n, NAMED_ROW)

    def receive(self, data, now):
        """Returns the id, if it has one, and whether the change is new."""
        verdict, name, more = classify(data)
        if name is None or \
                self.log.get(name, NAMED_ROW).state != NAMED:
            return name, False
        self.settle(name, data, now, 0)
        return name, True

    def settle(self, name, data, now, not_sent):
        verdict, _, more = classify(data)
        state = {"waits": WAITING, "invalid": INVALID}.get(verdict, APPLIED)
        if verdict == "valid":
            self.clock = received(self.clock, more.stamp, now)
            self.state.apply(name, more)
            self.name(named_by(more))
            if more.previous:
                self.name([more.previous])
        self.log[name] = row(state, not_sent, data, more)

    def retry(self, now, order, state=PENDING):
        """Settles again what waits, in this order, which only decides how
        far the clock gets."""
        for name in order:
            r = self.log[name]
            if r.state == state:
                self.settle(name, r.data, now, r.not_sent)

    def rebuild(self, now, order):
        self.state = State()
        for name, r in self.log.items():
            if r.state == APPLIED or r.state in (WAITING, INVALID) and \
                    classify(r.data)[0] == "valid":
                self.log[name] = r._replace(state=PENDING)
        self.retry(now, order)

    def wrote(self, data, now=None):
        """Applies an own change, after checking what the format and the
        clock leave no choice about. The clock of another program is not
        known."""
        verdict, name, change = classify(data)
        assert verdict == "valid", (verdict, data.hex()[:2000])
        assert name not in self.log, "an id that is there already"
        assert change.device == self.own, "another device"
        assert change.previous == self.previous, "another previous change"
        assert change.actions, "an empty change"
        if now is None:
            assert change.stamp > self.clock, "an older time"
        else:
            assert change.stamp == local_event(self.clock, now), (
                change.stamp, self.clock)
        self.clock, self.previous = change.stamp, name
        self.state.apply(name, change)
        self.name(named_by(change))
        self.log[name] = row(APPLIED, 1, data, change)
        return name

    def settled(self):
        return {n for n, r in self.log.items() if r.state >= APPLIED}

    def tables(self):
        return {**expected_tables(self.state, self.settled()),
                "change": self.log}


# Databases

def order(db):
    """The ids of the changes, by their numbers"""
    return [r[0] for r in db.execute("SELECT id FROM change ORDER BY n")]


def stored(db):
    """The rows of the changes, by their ids"""
    found = {}
    for n, name, length, data, *columns in db.execute(
            "SELECT c.n, c.id, c.length, c.bytes, c.state, c.not_sent, p.id, "
            "c.device, c.hlc_wall, c.hlc_counter FROM change c "
            "LEFT JOIN change p ON p.n = c.previous").fetchall():
        assert name and len(name) == 16, "a change without an id"
        parts = db.execute("SELECT part, bytes FROM change_part "
                           "WHERE change = ? ORDER BY part", (n,)).fetchall()
        assert not (parts and data is not None), "parts beside bytes"
        assert [p for p, _ in parts] == list(range(len(parts))), parts
        assert all(len(b) <= ITEM_CAP for _, b in parts)
        if parts:
            data = b"".join(b for _, b in parts)
        assert length == (None if data is None else len(data)), "the length"
        found[name] = Row(*columns, data)
    return found


def tables(db):
    """The tables that a log gives, with ids in place of local numbers"""
    def keyed(table, columns):
        return {(r[0], r[1]): tuple(r[2:]) for r in db.execute(
            "SELECT c.id, t.idx%s FROM %s t LEFT JOIN change c "
            "ON c.n = t.change" % (columns, table))}
    return {
        "edge": keyed("edge", ", s, l, o"), "node": keyed("node", ", t.n"),
        "data": keyed("data", ", t.n, hash, size, inline"),
        "tombstone": set(keyed("tombstone", "")),
        "node_time": {r[0]: r[1:] for r in db.execute(
            "SELECT * FROM node_time")}}


def expected_tables(state, settled):
    none = (None, None)
    return {
        "edge": state.edges,
        "node": {t: (n,) for t, n in state.nodes.items()},
        "data": state.data, "tombstone": state.tombstones(settled),
        "node_time": {n: (*(a or none), *(b or none))
                      for n, (a, b) in state.times.items()}}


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
    """The state that a database's log gives. Checks each row of the log
    against its bytes."""
    state, log = State(), stored(db)
    for name, r in log.items():
        if r.state == NAMED:
            assert r == NAMED_ROW, ("more than a name", r)
            continue
        verdict, own, more = classify(r.data)
        assert own == name, "stored under another id"
        assert r.state in {"valid": (PENDING, APPLIED), "waits": (WAITING,),
                           "invalid": (INVALID,)}[verdict], (verdict, r.state)
        assert r == row(r.state, r.not_sent, r.data, more), (
            "other columns", r[:6])
        if r.state == APPLIED:
            state.apply(name, more)
            assert named_by(more) <= set(log), "a tag of an unnamed change"
    return state


def check_database(db):
    """Whether the tables of a database are what its log gives. Returns what
    differs."""
    state = from_log(db)
    settled = {r[0] for r in db.execute(
        "SELECT id FROM change WHERE state IN (3, 4)")}
    return list(differences(tables(db), expected_tables(state, settled)))


def shape(actions):
    """The actions of a change whatever their order, with what the change
    itself made in place of its own tags"""
    def one(i):
        kind, thing, *rest = actions[i]
        if kind in (2, 4, 5):
            rest[-1] = tuple(sorted(
                (one(t) if type(t) is int else t for t in rest[-1]),
                key=repr))
        return (kind, thing, *rest)
    return Counter(repr(one(i)) for i in range(len(actions)))
