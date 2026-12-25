#!/usr/bin/env -S uv run --script
# /// script
# requires-python = ">=3.11"
# dependencies = ["cbor2==6.1.5", "cryptography==50.0.2"]
# ///
"""Generate operations.json, the test vectors of
docs/storage-sync-next/operations.md and of the segments in object-storage.md.

Independent of the Swift and Haskell implementations, which must reproduce
the bytes. The classifier below decides each vector's outcome and id from its
bytes alone, and the generator fails if a vector claims another one.
Run: ./generate-operations.py > operations.json
"""

import hashlib
import importlib.util
import json
import re
import sys
from pathlib import Path

import cbor2

sys.dont_write_bytecode = True
_spec = importlib.util.spec_from_file_location(
    "generate_encryption", Path(__file__).with_name("generate-encryption.py"))
encryption = importlib.util.module_from_spec(_spec)
_spec.loader.exec_module(encryption)

DEV_A, DEV_B = encryption.DEV_A, encryption.DEV_B
GRAPH = encryption.GRAPH
OTHER_GRAPH = encryption.OTHER_GRAPH
Malformed, Map, Reader = encryption.Malformed, encryption.Map, encryption.Reader
is_bytes, is_uint, is_wall = encryption.is_bytes, encryption.is_uint, encryption.is_wall
ascending = encryption.ascending
pattern, piece_bytes, in_pieces = (
    encryption.pattern, encryption.piece_bytes, encryption.in_pieces)

ITEM_CAP = 4 * 2**20 - 64 * 2**10
# Longer bytes are given in pieces.
MAX_HEX = 4_096
MAX_SEGMENT = 2**32
# What a segment that lists no others adds around a single change, at most
MAX_CHANGE = MAX_SEGMENT - 61
I63_MAX = 2**63 - 1
U32_MAX = 2**32 - 1
U64_MAX = 2**64 - 1
WALL = 1760000000000

ORIGIN = "000000000000"
N_A = "Ab3dEf6hIj9L"
N_Z = "Zz9yXx8wVv7U"
N_Q = "Qq1wEe2rTt3Y"
MEMBER = "Mm5bBb6eEe7R"
LABEL = "Ll6aAa7bBb8E"

# Ids of other changes, in ascending order, and random bytes.
ID_1 = bytes.fromhex("101112131415161718191a1b1c1d1e1f")
ID_2 = bytes.fromhex("a0a1a2a3a4a5a6a7a8a9aaabacadaeaf")
BEFORE = bytes.fromhex("505152535455565758595a5b5c5d5e5f")
RANDOM = bytes.fromhex("c0c1c2c3c4c5c6c7")
PROGRAM = "ge 1.4.2"
ZONE = 540


def sha256(data):
    return hashlib.sha256(data).digest()


# --- CBOR --------------------------------------------------------------------


class Encoded:
    """An item that is encoded as exactly these bytes."""

    def __init__(self, encoding):
        self.encoding = encoding


def floating(value):
    return Encoded(cbor2.dumps(value, canonical=True))


def head(major, n):
    if n < 24:
        return bytes([major << 5 | n])
    for info, width in ((24, 1), (25, 2), (26, 4), (27, 8)):
        if n < 1 << (8 * width):
            return bytes([major << 5 | info]) + n.to_bytes(width, "big")
    raise ValueError(n)


def canonical(value):
    """The deterministic encoding of RFC 8949 section 4.2.1. (cbor2 sorts map
    keys of mixed types in the older order, shortest encoding first.)"""
    if isinstance(value, Encoded):
        return value.encoding
    if isinstance(value, list):
        return head(4, len(value)) + b"".join(canonical(v) for v in value)
    if isinstance(value, dict):
        entries = sorted((canonical(k), canonical(v)) for k, v in value.items())
        return head(5, len(value)) + b"".join(k + v for k, v in entries)
    if isinstance(value, cbor2.CBORTag):
        return head(6, value.tag) + canonical(value.value)
    return cbor2.dumps(value, canonical=True)


def unsorted_map(*entries):
    """A map with its entries as given, which may break the encoding's rules."""
    return head(5, len(entries)) + b"".join(
        canonical(k) + canonical(v) for k, v in entries)


def nested(depth):
    """Arrays nested this deep around an integer."""
    return Encoded(b"\x81" * depth + b"\x00")


# --- Actions and operations --------------------------------------------------
#
# A tag is (change id, index), or the index alone for a tag of the same change.


def tags(*listed):
    return [t if isinstance(t, int) else list(t) for t in listed]


def add_edge(source, label, sink):
    return {0: 1, 1: source, 2: label, 3: sink}


def remove_edge(source, label, sink, *removed):
    return {0: 2, 1: source, 2: label, 3: sink, 4: tags(*removed)}


def add_node(node, created=None, modified=None):
    return ({0: 3, 1: node} | ({} if created is None else {5: list(created)})
            | ({} if modified is None else {6: modified}))


def remove_node(node, *removed):
    return {0: 4, 1: node, 4: tags(*removed)}


def set_data(node, content, *replaces, inline=True):
    out = {0: 5, 1: node, 2: None, 5: tags(*replaces)}
    if content is not None:
        out |= {2: sha256(content), 3: len(content)}
        if inline:
            out[4] = content
    return out


def operation(*actions, device=DEV_A, wall=WALL, counter=0, **changes):
    """A version-1 operation with fields replaced: k3=0 sets key 3 to 0."""
    return {0: 1, 1: device, 2: BEFORE, 3: wall, 4: counter, 5: list(actions),
            7: RANDOM, 8: PROGRAM, 9: ZONE,
            **{int(key[1:]): value for key, value in changes.items()}}


def without(value, key):
    return {k: v for k, v in value.items() if k != key}


def tag_json(tag):
    return tag if isinstance(tag, int) else [tag[0].hex(), tag[1]]


def action_json(a):
    """The structured form of a valid action."""
    kind = a[0]
    out = {"kind": kind}
    if kind in (1, 2):
        out |= {"source": a[1], "label": a[2], "sink": a[3]}
    else:
        out["node"] = a[1]
    if kind in (2, 4):
        out["removed"] = [tag_json(t) for t in a[4]]
    if kind == 3 and 5 in a:
        out["created"] = a[5]
    if kind == 3 and 6 in a:
        out["fileModified"] = a[6]
    if kind == 5:
        out["hash"] = a[2] and a[2].hex()
        if a[2] is not None:
            out["size"] = a[3]
        if 4 in a:
            if len(a[4]) > MAX_HEX:
                assert a[4] == pattern(len(a[4]))
                out["inlinePatternLength"] = len(a[4])
            else:
                out["inline"] = a[4].hex()
        out["replaces"] = [tag_json(t) for t in a[5]]
    return out


def operation_json(op):
    return {"device": op[1].hex(), "previous": op[2].hex() if 2 in op else None,
            "random": op[7].hex(), "wall": op[3], "counter": op[4],
            "import": op.get(6, False), "program": op[8], "zone": op[9],
            "actions": [action_json(a) for a in op[5]]}


# --- The classifier ----------------------------------------------------------


def key(n):
    return head(0, n)


def read_change(data):
    """The map of a change, read one item at a time: its values by encoded key,
    and its encoded actions. Raises Malformed if the bytes aren't such a map."""
    if len(data) > MAX_CHANGE:
        raise Malformed("over the limit of a change")
    reader = Reader(data)

    def item(level):
        start = reader.at
        value = reader.item(level)
        if reader.at - start > ITEM_CAP:
            raise Malformed("over the item cap")
        return value, data[start : reader.at]

    if data[:1] and data[0] >> 5 != 5:
        raise Malformed("not a map")
    change, actions, last = Map(), [], b""
    for _ in range(reader.head()[2]):
        _, encoded_key = item(2)
        if encoded_key <= last:
            raise Malformed("keys not ascending")
        last, start = encoded_key, reader.at
        if data[start : start + 1] and data[start] >> 5 == 4:
            elements = [item(3) for _ in range(reader.head()[2])]
            change[encoded_key] = [value for value, _ in elements]
            if encoded_key == key(5):
                actions = elements
        else:
            change[encoded_key], _ = item(2)
        change.raw[encoded_key] = data[start : reader.at]
    if reader.at != len(data):
        raise Malformed("bytes after the end")
    return change, actions


def join_map(raw):
    return head(5, len(raw)) + b"".join(k + v for k, v in raw.items())


def id_of(change, actions):
    """None if one of the three permanent keys is missing or of another type."""
    if not (is_uint(change.get(key(0))) and type(change.get(key(5))) is list
            and is_bytes(change.get(key(7)), 8)):
        return None
    hashed = hashlib.sha256()
    for a, encoded in actions:
        if type(a) is Map and a.get(key(0)) == 5 and type(a.get(key(4))) is bytes:
            encoded = join_map(a.raw | {key(4): canonical(sha256(a[key(4)]))})
        hashed.update(encoded)
    return sha256(join_map(change.raw | {key(5): canonical(hashed.digest())}))[:16]


# Each check returns what is wrong with a value, or None. "type" means that the
# value has another type than the field.


def check_bytes16(value, _):
    return None if is_bytes(value, 16) else "type"


def check_wall(value, _):
    return ("type" if type(value) is not int
            else None if is_wall(value) else "wall out of range")


def check_counter(value, _):
    return ("type" if type(value) is not int or value < 0
            else None if value < 2**32 else "counter too large")


def check_size(value, _):
    return ("type" if type(value) is not int or value < 0
            else None if is_uint(value) else "size too large")


def check_import(value, _):
    return None if value is True else "type"


def check_program(value, _):
    return None if type(value) is str else "type"


def check_zone(value, _):
    return ("type" if type(value) is not int
            else None if -1440 < value < 1440 else "zone out of range")


def check_nid(value, _):
    return ("type" if type(value) is not str
            else None if re.fullmatch("[0-9A-Za-z]{12}", value) else "not a node id")


def check_time(value, _):
    if type(value) is not list:
        return "type"
    if len(value) != 2:
        return "time not a pair"
    reason = check_wall(value[0], _) or check_counter(value[1], _)
    return "type in time" if reason == "type" else reason


def check_hash(value, _):
    return None if value is None or is_bytes(value, 32) else "type"


def check_content(value, _):
    return None if type(value) is bytes else "type"


def check_tags(value, index):
    if type(value) is not list:
        return "type"
    for tag in value:
        if type(tag) is list and len(tag) == 2 and is_bytes(tag[0], 16):
            tag, limit, reason = tag[1], 2**63, "index too large"
        else:
            limit, reason = index, "own index not below the action's"
        if type(tag) is not int or tag < 0:
            return "type of a tag"
        if tag >= limit:
            return reason
    encoded = [canonical(tag) for tag in value]
    if len(set(encoded)) < len(encoded):
        return "duplicate tag"
    return None if ascending(encoded) else "tags unsorted"


# The known fields: name, check, and whether the field must be present.
CHANGE_FIELDS = {
    1: ("device", check_bytes16, True), 2: ("previous", check_bytes16, False),
    3: ("wall", check_wall, True), 4: ("counter", check_counter, True),
    6: ("import", check_import, False), 8: ("program", check_program, True),
    9: ("zone", check_zone, True)}
EDGE = {1: ("source", check_nid, True), 2: ("label", check_nid, True),
        3: ("sink", check_nid, True)}
NODE = {1: ("node", check_nid, True)}
ACTION_FIELDS = {
    1: ("add-edge", EDGE),
    2: ("remove-edge", EDGE | {4: ("removed", check_tags, True)}),
    3: ("add-node", NODE | {5: ("time", check_time, False),
                            6: ("file-modified", check_wall, False)}),
    4: ("remove-node", NODE | {4: ("removed", check_tags, True)}),
    5: ("set-data", NODE | {2: ("hash", check_hash, True),
                            3: ("size", check_size, False),
                            4: ("content", check_content, False),
                            5: ("replaces", check_tags, True)})}
ANY_ACTION_KEYS = {0} | {k for _, fields in ACTION_FIELDS.values() for k in fields}

# What can be wrong beside a missing field and one of another type.
REASONS = {
    "wall out of range", "zone out of range", "counter too large", "size too large", "not a node id",
    "time not a pair", "type in time", "type of a tag", "index too large",
    "own index not below the action's", "duplicate tag", "tags unsorted",
    "action not a map", "kind missing", "kind not a uint", "kind too large",
    "hash without size", "deletion with size", "deletion with content",
    "another hash than the content's", "another size than the content's"}


def is_unknown(change, actions):
    """Whether it has an action kind or a map key that version 1 doesn't have."""
    if any(k not in map(key, range(10)) for k in change):
        return True
    for a, _ in actions:
        if type(a) is Map:
            kind = a.get(key(0))
            if is_uint(kind) and kind not in ACTION_FIELDS:
                return True
            known = ({0, *ACTION_FIELDS[kind][1]} if is_uint(kind) else ANY_ACTION_KEYS)
            if any(k not in map(key, known) for k in a):
                return True
    return False


def field_problems(place, fields, values, index=None):
    for n, (name, check, required) in fields.items():
        if key(n) in values:
            if reason := check(values[key(n)], index):
                yield f"{place} {name}", reason
        elif required:
            yield f"{place} {name}", "missing"


def problems(change, actions):
    """Every rule that a version-1 change breaks, as (place, reason)."""
    yield from field_problems("change", CHANGE_FIELDS, change)
    for index, (a, _) in enumerate(actions):
        if type(a) is not Map:
            yield "action", "action not a map"
            continue
        if key(0) not in a:
            yield "action", "kind missing"
            continue
        kind = a[key(0)]
        if type(kind) is not int or kind < 0:
            yield "action", "kind not a uint"
            continue
        if not is_uint(kind):
            yield "action", "kind too large"
            continue
        name, fields = ACTION_FIELDS[kind]
        yield from field_problems(name, fields, a, index)
        if kind == 5:
            yield from content_problems(a)


def content_problems(a):
    """The rules between the hash, the size and the content of a set-data."""
    if key(2) not in a or check_hash(a[key(2)], None):
        return
    content_hash, size, content = a[key(2)], a.get(key(3)), a.get(key(4))
    if content_hash is None:
        if key(3) in a:
            yield "set-data", "deletion with size"
        if key(4) in a:
            yield "set-data", "deletion with content"
        return
    if key(3) not in a:
        yield "set-data", "hash without size"
    if type(content) is bytes:
        if sha256(content) != content_hash:
            yield "set-data", "another hash than the content's"
        if is_uint(size) and size != len(content):
            yield "set-data", "another size than the content's"


def classify(data):
    """The outcome, the id or None, the version, and the rules it breaks."""
    try:
        change, actions = read_change(data)
    except Malformed:
        return "no-id", None, None, set()
    change_id = id_of(change, actions)
    if change_id is None:
        return "no-id", None, None, set()
    version = change[key(0)]
    if version != 1 or is_unknown(change, actions):
        return "waits", change_id, version, set()
    broken = set(problems(change, actions))
    return "invalid" if broken else "valid", change_id, version, broken


# --- Bytes in JSON -----------------------------------------------------------


def bytes_json(data, runs=()):
    """`cbor` as hex. Longer data is given as `pieces`; `runs` are its long
    parts in order, each with its JSON."""
    if len(data) <= MAX_HEX:
        return {"cbor": data.hex()}
    pieces, position = [], 0
    for run, run_json in runs:
        start = data.index(run, position)
        pieces += [{"hex": data[position:start].hex()}, run_json]
        position = start + len(run)
    pieces.append({"hex": data[position:].hex()})
    assert all(len(p.get("hex", "")) <= 2 * MAX_HEX for p in pieces)
    return in_pieces(data, pieces)


def pattern_run(length):
    return pattern(length), {"patternLength": length}


def repeat_run(unit, count):
    return unit * count, {"repeat": unit.hex(), "count": count}


# --- Valid operations --------------------------------------------------------

HELLO = b"hello"
# The same text precomposed, and with a combining accent.
CAFE_NFC = b"caf\xc3\xa9"
CAFE_NFD = b"cafe\xcc\x81"

# The largest inline content of a set-data that replaces nothing.
AT_CAP = ITEM_CAP - (len(canonical(set_data(N_A, pattern(2**20)))) - 2**20)
SET_AT_CAP = set_data(N_A, pattern(AT_CAP))
assert len(canonical(SET_AT_CAP)) == ITEM_CAP
SET_OVER_CAP = set_data(N_A, pattern(AT_CAP + 1))

MANY = ITEM_CAP + 1
ZEROS = repeat_run(b"\x00", MANY)

LARGEST_INTEGERS = operation(
    remove_node(N_A, *((ID_1, i) for i in (
        0, 23, 24, 255, 256, 65535, 65536, U32_MAX, 2**32, I63_MAX))),
    {0: 5, 1: N_A, 2: sha256(HELLO), 3: I63_MAX, 5: []},
    add_node(N_A, (I63_MAX, U32_MAX), I63_MAX),
    device=DEV_B, wall=I63_MAX, counter=U32_MAX, k9=1439)

# name, note, operation, long parts
VALID = [
    ("add-edge", "One add-edge. The label is a node.",
     operation(add_edge(ORIGIN, MEMBER, N_A))),
    ("first-of-a-database", "Without a previous id.",
     without(operation(add_edge(ORIGIN, MEMBER, N_A)), 2)),
    ("other-random-bytes", "The same edit as add-edge with other random bytes, "
     "which give it another id.",
     operation(add_edge(ORIGIN, MEMBER, N_A), k7=bytes(8))),
    ("add-node", "One add-node without a time.", operation(add_node(N_A))),
    ("add-node-time", "An add-node with the node's creation time.",
     operation(add_node(N_A, (1500000000000, 7)))),
    ("add-node-time-later", "A time later than the operation's timestamp. It is "
     "valid, and readers clamp it.", operation(add_node(N_A, (WALL * 2, U32_MAX)))),
    ("wall-before-1970", "The clock of a change can be negative.",
     operation(add_node(N_A), wall=-1)),
    ("wall-smallest", "The smallest wall time, -2^63.",
     operation(add_node(N_A), wall=-2**63)),
    ("add-node-time-before-1970", "The wall time of a node can be negative.",
     operation(add_node(N_A, (-1, 0)))),
    ("add-node-time-smallest", "The smallest wall time of a node, -2^63.",
     operation(add_node(N_A, (-2**63, 0)))),
    ("add-node-file-modified", "An imported file with its creation and modification "
     "dates.", operation(add_node(N_A, (1500000000000, 0), 1600000000000))),
    ("add-node-file-modified-before-1970", "A modification date can be negative.",
     operation(add_node(N_A, modified=-1))),
    ("add-node-file-modified-smallest", "Without a creation time, the smallest "
     "modification date, -2^63.", operation(add_node(N_A, modified=-2**63))),
    ("remove-edge", "Tags of two other changes, ordered by their ids and then by "
     "their indexes.",
     operation(remove_edge(ORIGIN, MEMBER, N_A, (ID_1, 0), (ID_1, 300), (ID_2, 2)),
               device=DEV_B, counter=3)),
    ("remove-edge-no-tags", "An empty list of removed tags.",
     operation(remove_edge(ORIGIN, MEMBER, N_A))),
    ("removes-its-own-add", "An action that removes a tag which an earlier "
     "action of the same operation added. Such a tag is the index alone.",
     operation(add_node(N_A), remove_node(N_A, 0))),
    ("own-tags-before-others", "Tags of the same operation come before those of "
     "others, whatever the ids. The indexes 23 and 24 differ in length.",
     operation(*[add_edge(ORIGIN, MEMBER, N_A)] * 25,
               remove_edge(ORIGIN, MEMBER, N_A, 0, 23, 24, (bytes(16), 0), (ID_1, 1)))),
    ("own-tag-of-a-removal", "Whether the named action creates anything isn't "
     "checked.", operation(remove_node(N_A), remove_node(N_A, 0))),
    ("set-data-inline", "The 5 bytes \"hello\", carried inline. The id is "
     "computed with their hash in their place.", operation(set_data(N_A, HELLO))),
    ("set-data-by-hash", "The operation set-data-inline without its content. It "
     "is another operation, with another id.",
     operation(set_data(N_A, HELLO, inline=False))),
    ("set-data-empty", "Content of 0 bytes, inline. It isn't a deletion.",
     operation(set_data(N_A, b""))),
    ("set-data-inline-over-1-KiB", "Inline content longer than writers put inline.",
     operation(set_data(N_A, pattern(1025)))),
    ("set-data-deletion", "A null hash, which replaces a version.",
     operation(set_data(N_A, None, (ID_1, 0)))),
    ("set-data-replaces", "Versions of two changes. They may never arrive.",
     operation(set_data(N_A, HELLO, (ID_1, 0), (ID_1, 10), (ID_2, 1)))),
    ("replaces-own-version", "The second set-data replaces the version that the "
     "first one writes.",
     operation(set_data(N_A, HELLO), set_data(N_A, b"other", 0, (ID_1, 0)))),
    ("replaces-version-of-another-node", "The second set-data replaces the "
     "version that the first one writes to another node. This is tolerated.",
     operation(set_data(N_A, HELLO), set_data(N_Z, b"other", 0))),
    ("canonically-equivalent-texts", "Two label texts that differ only in "
     "normalization: two contents with two hashes.",
     operation(set_data(N_A, CAFE_NFC), set_data(N_Z, CAFE_NFD))),
    ("delete-node", "The edges of a node, its data and the node.",
     operation(remove_edge(N_A, LABEL, N_Z, (ID_1, 1)),
               remove_edge(ORIGIN, MEMBER, N_A, (ID_1, 0), (ID_1, 4), (ID_2, 0)),
               set_data(N_A, None, (ID_2, 5)),
               remove_node(N_A, (ID_1, 2)))),
    ("no-actions", "Valid, though no writer writes it.", operation()),
    ("import", "An import, with key 6.",
     operation(add_node(N_A, (0, 0)), set_data(N_A, HELLO), k6=True)),
    ("zone-0", "UTC, which is a zone like any other.", operation(add_node(N_A), k9=0)),
    ("zone-negative", "New York in winter, 300 minutes behind UTC.",
     operation(add_node(N_A), k9=-300)),
    ("zone-largest", "A zone is below 1,440.", operation(add_node(N_A), k9=1439)),
    ("zone-smallest", "A zone is above -1,440.", operation(add_node(N_A), k9=-1439)),
    ("program-empty", "Readers accept any text.", operation(add_node(N_A), k8="")),
    ("program-65-bytes", "Programs choose a text of at most 64 bytes, but readers "
     "accept a longer one, and encoders write it.",
     operation(add_node(N_A), k8="p" * 65)),
    ("program-300-bytes", "As above, with a length in two bytes.",
     operation(add_node(N_A), k8="p" * 300)),
    ("program-line-end-and-nul", "Control characters are text too.",
     operation(add_node(N_A), k8="a" + chr(10) + chr(0) + "b")),
    ("program-composed", "A letter with an accent, as one character.",
     operation(add_node(N_A), k8=CAFE_NFC.decode())),
    ("program-decomposed", "The same text as two characters. Its bytes stay as they "
     "are, so the id is another one.",
     operation(add_node(N_A), k8=CAFE_NFD.decode())),
    ("largest-integers", "Every integer at its largest, and indexes at each "
     "width of their encoding.", LARGEST_INTEGERS),
    ("action-at-item-cap", "A set-data whose encoding has exactly 4,128,768 bytes.",
     operation(SET_AT_CAP), [pattern_run(AT_CAP)]),
    ("large-import", "An import of three actions of which two are at the item cap.",
     operation(SET_AT_CAP, add_node(N_Z, (1500000000000, 0)), SET_AT_CAP, k6=True),
     [pattern_run(AT_CAP)] * 2),
]

# --- Operations that wait for an upgrade -------------------------------------


def nid_change(**changes):
    """An add-node with fields of the operation replaced."""
    return operation(add_node(N_A), **changes)


# Under each key that some action has, a value that would fit there.
KEY_VALUES = {2: N_Z, 3: N_Z, 4: [], 5: [], 6: WALL}


def keys_of_other_kinds():
    """An action of each kind with each key that only other kinds have."""
    examples = {1: add_edge(N_A, LABEL, N_Z), 2: remove_edge(N_A, LABEL, N_Z),
                3: add_node(N_A), 4: remove_node(N_A), 5: set_data(N_A, HELLO)}
    # These two have names of their own below.
    named = {(1, 4), (5, 6)}
    for kind, (action, fields) in ACTION_FIELDS.items():
        for n, value in KEY_VALUES.items():
            if n not in fields and (kind, n) not in named:
                yield (f"{action}-key-{n}", f"Key {n} is of other kinds.", 1,
                       operation({**examples[kind], n: value}))


# name, note, format version, operation, long parts
WAITING = [
    ("version-2", "Format version 2 with another key.", 2,
     operation(k0=2, k10="later")),
    ("version-2-other-types", "Format version 2 with values that version 1 "
     "refuses under its own keys, and actions that aren't maps.", 2,
     operation(1, "a", [2], k0=2, k1="a", k2=None, k3=floating(1.5),
               k4=cbor2.CBORTag(42, [b"x"]), k6=U64_MAX, k8=b"ge", k9="UTC") | {
         "text": cbor2.undefined}),
    ("version-2-invalid-program", "Format version 2 with a program that is null and "
     "otherwise nothing that version 1 refuses.", 2, nid_change(k0=2, k8=None)),
    ("version-2-invalid-zone", "The same with a zone that is too large.", 2,
     nid_change(k0=2, k9=1440)),
    ("version-2-permanent-keys", "Format version 2 with the three permanent keys "
     "alone. The content of a set-data is replaced by its hash for the id here too.",
     2, {0: 2, 5: [set_data(N_A, HELLO)], 7: RANDOM}),
    ("v2-uint-kind", "Kind 5 with content and nothing else, neither a node nor a hash. "
     "The content is replaced by its hash for the id.", 2,
     {0: 2, 5: [{0: 5, 4: b"a"}], 7: RANDOM}),
    ("v2-float-kind", "The same with kind 5.0, for which nothing is replaced.", 2,
     {0: 2, 5: [{0: floating(5.0), 4: b"a"}], 7: RANDOM}),
    ("v2-tagged-kind", "The same with a 5 in a tag. Nothing is replaced either.", 2,
     {0: 2, 5: [{0: cbor2.CBORTag(1, 5), 4: b"a"}], 7: RANDOM}),
    ("v2-text-key", "The same with kind 5 and a key that is text. The content is "
     "replaced.", 2, {0: 2, 5: [{0: 5, 4: b"a", "text": 0}], 7: RANDOM}),
    ("version-2-invalid-actions", "Format version 2 with actions that version 1 "
     "refuses: no node, no kind, a kind that is too large, tags out of order, and "
     "content that is another than the hash says or is text.", 2,
     operation({0: 3}, {1: N_A}, {0: 2**63}, remove_node(N_A, (ID_2, 0), (ID_1, 0)),
               {**set_data(N_A, HELLO), 4: b"jello"},
               {**set_data(N_A, HELLO), 4: "hello"}, k0=2)),
    ("version-0", "Format version 0, which nothing defines.", 0, operation(k0=0)),
    ("version-largest", "Format version 2^63 - 1.", I63_MAX, operation(k0=I63_MAX)),
    ("kind-0", "The reserved action kind.", 1, operation({0: 0})),
    ("kind-unknown", "Kind 99 between two known actions, which wait too.", 1,
     operation(add_node(N_Q), {0: 99, 1: N_Q, 2: [1, 2, 3], 3: None},
               add_edge(N_Q, LABEL, N_Q))),
    ("kind-unknown-with-bytes", "Bytes under key 4 of another kind than 5 aren't "
     "replaced for the id.", 1, operation({0: 99, 4: HELLO})),
    ("kind-largest", "Kind 2^63 - 1.", 1, operation({0: I63_MAX})),
    ("key-in-operation", "Key 10 of the operation.", 1, nid_change(k10=0)),
    ("key-in-action", "Key 4 of an add-edge. Other kinds have a key 4, but this "
     "one doesn't.", 1, operation({**add_edge(N_A, LABEL, N_Z), 4: []})),
    ("key-8-in-action", "Only the operation has a key 8.", 1,
     operation({**add_node(N_A), 8: PROGRAM})),
    ("key-9-in-action", "Only the operation has a key 9.", 1,
     operation({**add_node(N_A), 9: ZONE})),
    ("key-in-set-data", "Key 6 of a set-data.", 1,
     operation({**set_data(N_A, HELLO), 6: True})),
    *keys_of_other_kinds(),
    *((f"tag-{tag}-{name}", f"Tag {tag} is for big integers, but no rule looks at "
       f"what a tag means. {note}", 1, nid_change(k10=cbor2.CBORTag(tag, content)))
      for tag in (2, 3) for name, note, content in (
          ("text", "Its content is text.", "text"),
          ("leading-zeros", "Its bytes have leading zeros.", bytes(8) + b"\x01" * 9),
          ("small", "The integer would fit a plain one.", b"\x01"),
          ("no-bytes", "It has no bytes.", b""))),
    ("keys-of-other-types", "Keys that aren't unsigned integers. They sort by "
     "the bytes of their encodings.", 1,
     operation({**add_node(N_A), "note": "text key"}) | {"later": 1, -1: 2}),
    ("both-zeros", "0.0 and -0.0 are two keys of the map under an unknown key.", 1,
     nid_change(k10=Encoded(unsorted_map((floating(0.0), 0), (floating(-0.0), 1))))),
    ("one-twice-as-key", "So are 1, true and 1.0 three keys.", 1,
     nid_change(k10=Encoded(unsorted_map((1, 0), (True, 1), (floating(1.0), 2))))),
    ("values-of-other-types", "Values of every type under unknown keys.", 1,
     operation({**add_node(N_A), 9: -1, 7: floating(1.5), 8: True}) | {
         10: floating(100000.0), 11: floating(1.1), 12: cbor2.undefined,
         13: cbor2.CBORTag(1, WALL), 14: {"text key": 1, 2: [None, True]}, 15: U64_MAX,
         16: cbor2.CBORSimpleValue(32), 17: Encoded(bytes.fromhex("f97c01")),
         18: -(2**64)}),
    ("unknown-key-with-invalid-field", "The wall time is a float, but unknown "
     "things are decided first.", 1,
     operation({**add_node(N_A), 9: "later"}, k3=floating(1.0))),
    ("unknown-key-with-invalid-program", "The program is a byte string.", 1,
     nid_change(k8=PROGRAM.encode(), k10=0)),
    ("unknown-key-with-invalid-zone", "The zone is too large.", 1,
     nid_change(k9=1440, k10=0)),
    ("unknown-key-with-invalid-action", "Its action isn't a map.", 1,
     operation([3, N_A], k10=0)),
    ("unknown-kind-with-invalid-action", "The add-node before it has no node.", 1,
     operation({0: 3}, {0: 99})),
    ("unknown-key-without-kind", "Without a kind, the keys that no action uses "
     "are unknown.", 1, operation({1: N_A, 9: 0})),
    ("unknown-key-with-text-kind", "The same with a malformed kind.", 1,
     operation({0: "3", 1: N_A, 9: 0})),
    ("unknown-key-with-kind-2^63", "The same with a kind that is too large.", 1,
     operation({0: 2**63, 9: 0})),
    ("unknown-key-with-missing-fields", "Only the permanent keys and an unknown "
     "one.", 1, {0: 1, 5: [], 7: RANDOM, 10: 0}),
    ("depth-16", "The deepest nesting allowed, under an unknown key: 15 arrays "
     "in the operation's map.", 1, nid_change(k10=nested(15))),
    ("value-at-item-cap", "A byte string under an unknown key whose encoding has "
     "exactly 4,128,768 bytes.", 1, nid_change(k10=pattern(ITEM_CAP - 5)),
     [pattern_run(ITEM_CAP - 5)]),
    ("key-at-item-cap", "An unknown key of that size.", 1,
     nid_change() | {pattern(ITEM_CAP - 5): 0}, [pattern_run(ITEM_CAP - 5)]),
    ("array-over-item-cap", "An array under an unknown key, with more elements "
     "than the item cap has bytes. Only its elements are items.", 1,
     nid_change(k10=Encoded(head(4, MANY) + ZEROS[0])), [ZEROS]),
]

# --- Invalid operations ------------------------------------------------------

INLINE = set_data(N_A, HELLO)
BY_HASH = set_data(N_A, HELLO, inline=False)
DELETION = set_data(N_A, None)
EXAMPLES = {
    1: add_edge(N_A, LABEL, N_Z), 2: remove_edge(N_A, LABEL, N_Z, (ID_1, 0)),
    3: add_node(N_A, (WALL, 0), WALL), 4: remove_node(N_A, (ID_1, 0)), 5: BY_HASH}


def missing_and_false():
    """For each known field, an operation without it, if it must be present, and
    one in which it is false, which no field can be."""
    for n, (name, _, required) in CHANGE_FIELDS.items():
        if required:
            yield f"{name}-missing", f"No {name}.", without(nid_change(), n)
        yield (f"{name}-false", "No known field can be false.",
               nid_change(**{f"k{n}": False}))
    for kind, (action, fields) in ACTION_FIELDS.items():
        for n, (name, _, required) in fields.items():
            example = EXAMPLES[kind]
            if required:
                yield (f"{action}-{name}-missing", f"Key {n} is missing.",
                       operation(without(example, n)))
            yield (f"{action}-{name}-false", "No known field can be false.",
                   operation({**example, n: False}))


# name, note, operation, long parts
INVALID = [
    *missing_and_false(),
    ("device-short", "A device of 15 bytes.", nid_change(k1=DEV_A[:15])),
    ("device-long", "A device of 17 bytes.", nid_change(k1=DEV_A + b"\x00")),
    ("device-text", "A device that is text.", nid_change(k1=N_A + "abcd")),
    ("previous-short", "A previous id of 15 bytes.", nid_change(k2=BEFORE[:15])),
    ("previous-null", "The first operation of a database leaves it out.",
     nid_change(k2=None)),
    ("previous-number", "A previous id that is a number.", nid_change(k2=1)),
    ("wall-2^63", "A wall time is below 2^63.", nid_change(k3=2**63)),
    ("wall-below-smallest", "The wall time is below -2^63.", nid_change(k3=-2**63 - 1)),
    ("wall-float", "A known field that holds a float.", nid_change(k3=floating(1.0))),
    ("wall-tagged", "A known field that holds a tag.",
     nid_change(k3=cbor2.CBORTag(1, WALL))),
    ("counter-negative", "A known field that holds a negative integer.",
     nid_change(k4=-1)),
    ("counter-2^32", "The counter is below 2^32.", nid_change(k4=2**32)),
    ("import-1", "The import flag is only ever true.", nid_change(k6=1)),
    ("import-null", "As above.", nid_change(k6=None)),
    ("import-array", "As above.", nid_change(k6=[True])),
    ("import-without-program", "An import has a program too.",
     without(nid_change(k6=True), 8)),
    ("import-without-zone", "An import has a zone too.",
     without(nid_change(k6=True), 9)),
    ("program-bytes", "A program that is a byte string.",
     nid_change(k8=PROGRAM.encode())),
    ("program-null", "Null isn't a text.", nid_change(k8=None)),
    ("program-tagged", "A tagged text isn't a text.",
     nid_change(k8=cbor2.CBORTag(0, PROGRAM))),
    ("zone-1440", "A zone is below 1,440.", nid_change(k9=1440)),
    ("zone-minus-1440", "A zone is above -1,440.", nid_change(k9=-1440)),
    ("zone-66076", "540 more than 2^16, which 16 bits would cut to 540.",
     nid_change(k9=2**16 + 540)),
    ("zone-2^64-1", "64 bits with a sign would make it -1.", nid_change(k9=U64_MAX)),
    ("zone-minus-2^64", "64 bits would cut it to 0.", nid_change(k9=-2**64)),
    ("zone-2^63-1", "The largest number of 64 bits with a sign.",
     nid_change(k9=2**63 - 1)),
    ("zone-minus-2^63", "The smallest one, whose absolute value doesn't fit into 64 "
     "bits.", nid_change(k9=-2**63)),
    ("zone-null", "Null isn't a number.", nid_change(k9=None)),
    ("zone-text", "A zone that is text.", nid_change(k9="540")),
    ("zone-tagged", "A tagged number isn't a number.",
     nid_change(k9=cbor2.CBORTag(1, ZONE))),
    ("zone-float", "540.0 isn't an integer.", nid_change(k9=floating(540.0))),
    ("action-not-map", "An action that is an array.", operation([3, N_A])),
    ("kind-missing", "An action without a kind.", operation({1: N_A})),
    ("kind-missing-other-keys", "Without a kind, the keys that some action uses "
     "aren't unknown.", operation({1: N_A, 2: N_A, 3: N_A, 4: [], 5: [], 6: WALL})),
    ("kind-text", "A kind that is text.", operation({0: "3", 1: N_A})),
    ("kind-negative", "A kind that is negative.", operation({0: -1})),
    ("kind-2^63", "No kind is 2^63 or more, known or not.", operation({0: 2**63})),
    ("edge-label-text", "The label is text, not a node.",
     operation(add_edge(N_A, "next to", N_Z))),
    ("edge-source-bytes", "A node id as a byte string.",
     operation(add_edge(N_A.encode(), LABEL, N_Z))),
    ("node-too-short", "A node id of 11 characters.", operation(add_node(N_A[:11]))),
    ("node-too-long", "A node id of 13 characters.", operation(add_node(N_A + "x"))),
    ("node-line-feed", "A node id with a line feed after its 12 characters.",
     operation(add_node(N_A + chr(10)))),
    ("node-not-base62", "A node id with a hyphen.", operation(add_node(N_A[:11] + "-"))),
    ("node-not-ascii", "A node id of 12 characters and 13 bytes.",
     operation(add_node(N_A[:11] + chr(0xE9)))),
    ("time-integer", "A creation time that is an integer.",
     operation({**add_node(N_A), 5: WALL})),
    ("time-one-element", "A creation time without a counter.",
     operation(add_node(N_A, (WALL,)))),
    ("time-three-elements", "A creation time with a device.",
     operation(add_node(N_A, (WALL, 0, DEV_A)))),
    ("time-wall-float", "Its wall time is a float.",
     operation(add_node(N_A, (floating(1.0), 0)))),
    ("time-counter-negative", "Its counter is negative.",
     operation(add_node(N_A, (WALL, -1)))),
    ("time-counter-2^32", "The counter is below 2^32 here too.",
     operation(add_node(N_A, (WALL, 2**32)))),
    ("time-below-smallest", "The wall time is below -2^63.",
     operation(add_node(N_A, (-2**63 - 1, 0)))),
    ("time-too-large", "The wall time is below 2^63 here too.",
     operation(add_node(N_A, (2**63, 0)))),
    ("time-null", "An unknown time is left out, not null.",
     operation({**add_node(N_A), 5: None})),
    ("file-modified-array", "A file's modification date with a counter.",
     operation(add_node(N_A, modified=[WALL, 0]))),
    ("file-modified-null", "An unknown date is left out, not null.",
     operation({**add_node(N_A), 6: None})),
    ("file-modified-below-smallest", "It is a wall time.",
     operation(add_node(N_A, modified=-2**63 - 1))),
    ("file-modified-too-large", "It is below 2^63.",
     operation(add_node(N_A, modified=2**63))),
    ("removed-unsorted-id", "Tags are ordered by the bytes of the ids.",
     operation(remove_node(N_A, (ID_2, 0), (ID_1, 0)))),
    ("removed-unsorted-index", "Then by index.",
     operation(remove_edge(N_A, LABEL, N_Z, (ID_1, 256), (ID_1, 24)))),
    ("removed-own-after-other", "A tag of the same operation comes before those "
     "of others.", operation(add_node(N_A), remove_node(N_A, (bytes(16), 0), 0))),
    ("removed-own-unsorted", "Tags of the same operation are ordered by index.",
     operation(add_node(N_A), add_node(N_A), remove_node(N_A, 1, 0))),
    ("removed-duplicate", "A tag is listed once.",
     operation(remove_node(N_A, (ID_1, 0), (ID_1, 0)))),
    ("removed-own-duplicate", "Also a tag of the same operation.",
     operation(add_node(N_A), remove_node(N_A, 0, 0))),
    ("own-tag-of-the-action-itself", "An action can't list its own tag.",
     operation(add_node(N_A), remove_node(N_A, 1))),
    ("own-tag-of-the-only-action", "The first action can't list a tag of the same "
     "operation.", operation(remove_node(N_A, 0))),
    ("own-tag-of-a-later-action", "An action can't list the tag of a later one.",
     operation(add_node(N_A), remove_node(N_A, 2), add_node(N_A))),
    ("own-tag-past-the-last-action", "The index is that of no action.",
     operation(add_node(N_A), remove_node(N_A, 2))),
    ("replaces-the-version-it-writes", "The rule for tags of the same operation "
     "holds in a replaces list too.",
     operation(add_node(N_A), set_data(N_A, HELLO, 1))),
    ("tag-own-index-negative", "An index is unsigned.",
     operation(add_node(N_A), remove_node(N_A, -1))),
    ("tag-one-element", "A tag without an index.",
     operation(remove_node(N_A, (ID_1,)))),
    ("tag-three-elements", "A tag with another element.",
     operation(remove_node(N_A, (ID_1, 0, 0)))),
    ("tag-own-in-array", "A tag of the same operation is the index alone.",
     operation(add_node(N_A), remove_node(N_A, (0,)))),
    ("tag-short-id", "An id of 15 bytes.", operation(remove_node(N_A, (ID_1[:15], 0)))),
    ("tag-index-text", "An index that is text.",
     operation(remove_node(N_A, (ID_1, "0")))),
    ("tag-index-2^63", "The index of a tag is below 2^63.",
     operation(remove_node(N_A, (ID_1, 2**63)))),
    ("replaces-unsorted", "Its order is that of removed tags.",
     operation(set_data(N_A, HELLO, (ID_2, 0), (ID_1, 0)))),
    ("hash-short", "A hash of 31 bytes.",
     operation({**BY_HASH, 2: sha256(HELLO)[:31]})),
    ("size-missing", "A hash without a size.", operation(without(BY_HASH, 3))),
    ("size-negative", "A size is unsigned.", operation({**BY_HASH, 3: -1})),
    ("size-2^63", "The size of a content is below 2^63.",
     operation({**BY_HASH, 3: 2**63})),
    ("deletion-with-size", "A size without a hash.", operation({**DELETION, 3: 0})),
    ("deletion-with-inline", "Inline content without a hash.",
     operation({**DELETION, 4: b""})),
    ("inline-other-hash", "Inline content of the right size whose hash is another.",
     operation({**INLINE, 4: b"jello"})),
    ("inline-other-size", "Inline content with the right hash and another size.",
     operation({**INLINE, 3: 6})),
    ("inline-text", "Inline content as text. It isn't replaced for the id.",
     operation({**INLINE, 4: "hello"})),
    ("invalid-after-valid", "One invalid action makes the whole operation invalid.",
     operation(add_node(N_A), add_node("a"))),
    ("more-actions-than-window-bytes", "4,128,769 actions that are integers. The "
     "item cap doesn't limit the count of an action array, so the operation has "
     "an id.", operation(k5=Encoded(head(4, MANY) + ZEROS[0])), [ZEROS]),
]

# --- Operations without an id ------------------------------------------------

VALID_BYTES = canonical(nid_change())


def malformed(k5):
    """An operation whose actions have this encoding."""
    return canonical(operation(k5=Encoded(k5)))


# name, note, bytes, long parts
NO_ID = [
    ("not-a-map", "An array.", canonical([1, [], RANDOM])),
    ("version-missing", "No format version.", canonical(without(nid_change(), 0))),
    ("version-text", "A format version that is text.", canonical(nid_change(k0="1"))),
    ("version-negative", "A format version that is negative.",
     canonical(nid_change(k0=-1))),
    ("version-float", "A format version that is a float.",
     canonical(nid_change(k0=floating(1.0)))),
    ("version-2^63", "Format versions are below 2^63.",
     canonical(nid_change(k0=2**63))),
    ("actions-missing", "No actions.", canonical(without(nid_change(), 5))),
    ("actions-not-array", "The actions are a map.",
     canonical(nid_change(k5=add_node(N_A)))),
    ("actions-null", "The actions are null.", canonical(nid_change(k5=None))),
    ("actions-tagged", "An array in a tag isn't an array.",
     canonical(nid_change(k5=cbor2.CBORTag(1, [])))),
    ("random-missing", "No random bytes.", canonical(without(nid_change(), 7))),
    ("random-short", "7 random bytes.", canonical(nid_change(k7=RANDOM[:7]))),
    ("random-long", "9 random bytes.", canonical(nid_change(k7=RANDOM + b"\x00"))),
    ("random-text", "Random bytes that are text.",
     canonical(nid_change(k7="abcdefgh"))),
    ("random-missing-other-version", "The permanent keys are needed in every "
     "version.", canonical(without(operation(k0=2), 7))),
    ("empty", "No bytes.", b""),
    ("trailing-byte", "A byte after a valid operation.", VALID_BYTES + b"\x00"),
    ("cut", "A valid operation without its last byte.", VALID_BYTES[:-1]),
    ("unsorted-keys", "Key 1 before key 0.",
     unsorted_map((1, DEV_A), (0, 1), *list(nid_change().items())[2:])),
    ("duplicate-key", "Key 9 twice.",
     unsorted_map(*nid_change().items(), (9, ZONE))),
    ("indefinite-map", "A map of indefinite length.",
     b"\xbf" + VALID_BYTES[1:] + b"\xff"),
    ("indefinite-actions", "An action array of indefinite length.",
     malformed(b"\x9f\xff")),
    ("long-form-action-count", "An action count in more bytes than it needs.",
     malformed(b"\x98\x00")),
    ("long-form-float", "1.5 in 32 bits, under an unknown key.",
     canonical(nid_change(k10=Encoded(bytes.fromhex("fa3fc00000"))))),
    ("invalid-utf-8", "A node id with a byte that no UTF-8 text has.",
     canonical(operation(add_node(Encoded(b"\x6c" + N_A[:11].encode() + b"\xff"))))),
    ("overlong-utf-8", "A node id with U+002F in two bytes.",
     canonical(operation(add_node(Encoded(b"\x6c" + N_A[:10].encode() + b"\xc0\xaf"))))),
    ("surrogate-in-text", "A node id with the surrogate U+D800.",
     canonical(operation(add_node(Encoded(b"\x6c" + N_A[:9].encode() + b"\xed\xa0\x80"))))),
    ("surrogate-under-unknown-key", "Text that no field needs is checked too.",
     canonical(nid_change(k10=Encoded(b"\x63\xed\xa0\x80")))),
    ("depth-17", "An unknown key nested one level too deep.",
     canonical(nid_change(k10=nested(16)))),
    ("action-count-too-large", "2^40 actions are announced and one follows.",
     malformed(head(4, 2**40) + canonical(add_node(N_A)))),
    ("count-in-item-too-large", "An array inside a value announces 2^40 elements.",
     canonical(nid_change(k10={0: Encoded(head(4, 2**40) + b"\x00")}))),
    ("action-over-item-cap", "An action one byte longer than the item cap.",
     canonical(operation(SET_OVER_CAP)), [pattern_run(AT_CAP + 1)]),
    ("value-over-item-cap", "The same for a value under an unknown key.",
     canonical(nid_change(k10=pattern(ITEM_CAP - 4))), [pattern_run(ITEM_CAP - 4)]),
    ("element-over-item-cap", "The same for an element of an array there.",
     canonical(nid_change(k10=[pattern(ITEM_CAP - 4)])), [pattern_run(ITEM_CAP - 4)]),
    ("map-over-item-cap", "A map is one item, whatever its entries.",
     canonical(nid_change(k10={0: pattern(2**21), 1: pattern(2**21)})),
     [pattern_run(2**21)] * 2),
    ("tagged-array-over-item-cap", "So is an array in a tag.",
     canonical(nid_change(k10=Encoded(b"\xc1" + head(4, MANY) + ZEROS[0]))), [ZEROS]),
    ("key-over-item-cap", "The same for a key.",
     canonical(nid_change() | {pattern(ITEM_CAP - 4): 0}), [pattern_run(ITEM_CAP - 4)]),
    ("not-a-map-over-item-cap", "A byte string.",
     canonical(pattern(ITEM_CAP - 4)), [pattern_run(ITEM_CAP - 4)]),
    ("item-over-cap-other-version", "The item cap holds in every format version.",
     canonical(operation(k0=2, k3=pattern(ITEM_CAP - 4))), [pattern_run(ITEM_CAP - 4)]),
]


def operations_json():
    vectors = [
        *((outcome, 1, name, note, op, runs)
          for outcome, listed in (("valid", VALID), ("invalid", INVALID))
          for name, note, op, *runs in listed),
        *(("waits", version, name, note, op, runs)
          for name, note, version, op, *runs in WAITING),
        *(("no-id", None, name, note, data, runs) for name, note, data, *runs in NO_ID)]
    order = ["valid", "waits", "invalid", "no-id"]
    out, broken_alone = [], set()
    for outcome, version, name, note, op, runs in sorted(
            vectors, key=lambda v: order.index(v[0])):
        data = op if outcome == "no-id" else canonical(op)
        *found, broken = classify(data)
        assert found[::2] == [outcome, version], (name, found, broken)
        vector = {"name": name, "note": note, "outcome": outcome}
        if outcome != "no-id":
            vector["id"] = found[1].hex()
        if outcome == "valid":
            assert data == cbor2.dumps(op, canonical=True), name
            assert found[1] == encryption.change_id(op), name
            vector["operation"] = operation_json(op)
        if outcome == "waits":
            vector["version"] = version
        if outcome == "invalid":
            assert len(broken) == 1, (name, broken)
            broken_alone |= broken
        out.append(vector | bytes_json(data, *runs))
    check_coverage(broken_alone)
    for field in ("name", "id"):
        values = [v[field] for v in out if field in v]
        assert len(set(values)) == len(values), field
    return out


def check_coverage(broken_alone):
    """Each rule must be the only one that some invalid vector breaks."""
    tables = [("change", CHANGE_FIELDS), *ACTION_FIELDS.values()]
    for place, fields in tables:
        for name, _, required in fields.values():
            for reason in ("type", *(["missing"] if required else [])):
                assert (f"{place} {name}", reason) in broken_alone, (place, name, reason)
    assert {reason for _, reason in broken_alone} == REASONS | {"type", "missing"}


def check_change_ids():
    """The ids of change-ids.json, which another generator computes."""
    given = json.loads(Path(__file__).with_name("change-ids.json").read_text())
    for vector in given["changeIds"]:
        assert classify(bytes.fromhex(vector["change"]))[1].hex() == vector["id"]
    for vector in given["noId"]:
        assert classify(bytes.fromhex(vector["change"]))[0] == "no-id"
    listed = given["changesOfASegment"]
    ids = [classify(c)[1] for c in encryption.decode(bytes.fromhex(listed["items"]))]
    assert [i and i.hex() for i in ids] == listed["ids"]


# --- Segments ----------------------------------------------------------------


def small(n, device=DEV_A):
    return canonical(operation(add_node(N_A), device=device, k7=bytes([n] * 8)))


def segment_bytes(first, last, changes, lists=(), device=DEV_A, graph=GRAPH, version=1):
    return canonical(
        [version, graph.id, device, first, last, list(lists), list(changes)])


def entry(first, last, content):
    """What element 5 of a merged segment says of the segment with this content."""
    return [first, last, GRAPH.tag(encryption.SEGMENT, content)[:16]]


def is_entry(value):
    return (type(value) is list and len(value) == 3 and is_uint(value[0])
            and is_uint(value[1]) and is_bytes(value[2], 16))


def segment_outcome(content, device, first, last):
    """For the device and the positions of the name."""
    version = encryption.format_version(content)
    if version not in (None, 1):
        return "newer-version"
    if len(content) > MAX_SEGMENT or not 0 < first <= last <= I63_MAX:
        return "invalid"
    try:
        s = encryption.decode(content)
    except Malformed:
        return "invalid"
    valid = (
        version == 1 and len(s) == 7 and all(map(is_uint, s[3:5]))
        and s[1:5] == [GRAPH.id, device, first, last]
        and type(s[5]) is list and all(map(is_entry, s[5]))
        and ascending([canonical(e) for e in s[5]])
        and all(e[0] <= e[1] and first <= e[0] and e[1] <= last for e in s[5])
        and type(s[6]) is list and all(type(c) is bytes for c in s[6]))
    return "valid" if valid else "invalid"


LARGE_OP = canonical(operation(SET_AT_CAP, SET_AT_CAP))
HALF = 1_500_000
HALVES = [canonical(operation(set_data(N_A, pattern(HALF)), k7=bytes([n] * 8)))
          for n in (1, 2, 3)]
WAITS = canonical(nid_change(k10=0))
UNKNOWN_VERSION = canonical(operation(k0=2, k10="later"))
BROKEN = canonical(nid_change(k4=2**32))

# Three segments of one log, of which two start at position 1.
AT_1 = segment_bytes(1, 1, [small(1)])
AGAIN_AT_1 = segment_bytes(1, 1, [small(2)])
AT_2 = segment_bytes(2, 3, [small(1), small(2)])
E_1, E_AGAIN, E_2 = entry(1, 1, AT_1), entry(1, 1, AGAIN_AT_1), entry(2, 3, AT_2)
AT_1_BOTH = sorted([E_1, E_AGAIN], key=canonical)

# The smallest changes there are, which differ in their random bytes. More than 1,000
# operations are given by their number, length and ids.
MANY_CHANGES = 97_000
MANY_LISTED = 1_000


def smallest(random):
    return canonical({0: 1, 1: DEV_A, 3: 0, 4: 0, 5: [], 7: random, 8: "", 9: 0})


def smallest_run():
    change = canonical(smallest(bytes(8)))
    at = change.index(b"\x07\x48") + 2
    run = {"numbersBelow": MANY_CHANGES, "before": change[:at].hex(),
           "after": change[at + 8 :].hex()}
    return piece_bytes(run), run


SMALL_CHANGES = segment_bytes(
    1, MANY_CHANGES, [smallest(i.to_bytes(8, "big")) for i in range(MANY_CHANGES)])
assert ITEM_CAP < len(SMALL_CHANGES) < 4 * 2**20
WITHOUT_ID = segment_bytes(1, 1, [b"\xff"])

# name, note, first and last position, content, long parts
VALID_SEGMENTS = [
    ("one-operation", "A segment of one operation.", 1, 1, AT_1),
    ("another-at-the-same-position", "A refused upload can leave a segment at a "
     "position that another one takes too. Their names differ.", 1, 1, AGAIN_AT_1),
    ("operations-again", "The operations of the two segments before, again.",
     2, 3, AT_2),
    ("operations-of-two-devices", "Whoever wrote them, and in any order.", 7, 9,
     segment_bytes(7, 9, [small(3), small(1, DEV_B), small(2)])),
    ("largest-position", "Position 2^63 - 1.", I63_MAX, I63_MAX,
     segment_bytes(I63_MAX, I63_MAX, [canonical(LARGEST_INTEGERS)])),
    ("no-operations", "It holds nothing. No writer writes it.", 1, 1,
     segment_bytes(1, 1, [])),
    ("operations-that-dont-apply", "One of an unknown version, one with an "
     "unknown key and an invalid one, before a valid one that applies. The bytes "
     "of all of them are kept.", 19, 22,
     segment_bytes(19, 22, [UNKNOWN_VERSION, WAITS, BROKEN, small(1)])),
    ("operations-without-an-id", "An array, no bytes and a cut operation between "
     "two valid ones, which apply.", 1, 5,
     segment_bytes(1, 5, [small(1), canonical([1, [], RANDOM]), b"", small(3)[:-1],
                          small(2)])),
    ("lists-others-more-operations", "Two operations at one position, from the two "
     "segments that it lists: one-operation and another-at-the-same-position.", 1, 1,
     segment_bytes(1, 1, [small(1), small(2)], AT_1_BOTH)),
    ("lists-others-fewer-operations", "Two operations at three positions. It lists "
     "one-operation and operations-again, which share an operation.", 1, 3,
     segment_bytes(1, 3, [small(1), small(2)], [E_1, E_2])),
    ("lists-others-without-an-id", "An entry without an id, which came from the segment "
     "that it lists. Only the entry is skipped, and the segment that it lists counts as "
     "read.", 1, 2, segment_bytes(1, 2, [b"\xff"], [entry(1, 1, WITHOUT_ID)])),
    ("small-changes", "97,000 changes without actions. The whole segment is longer than "
     "the item cap and within 4 MiB.", 1, MANY_CHANGES, SMALL_CHANGES, [smallest_run()]),
    ("large-operation", "An operation of two actions at the item cap, alone.", 1, 1,
     segment_bytes(1, 1, [LARGE_OP]), [pattern_run(AT_CAP)] * 2),
    ("over-4-MiB", "Three operations over 4 MiB together. Writers don't write "
     "it, but it is valid.", 1, 3, segment_bytes(1, 3, HALVES), [pattern_run(HALF)] * 3),
]


def frame(index, value, first=1, last=1):
    """The segment one-operation with an element replaced."""
    elements = [1, GRAPH.id, DEV_A, first, last, [], [small(1)]]
    return canonical(elements[:index] + [value] + elements[index + 1 :])


def listing(*entries):
    """A segment of the positions 2 to 3 that lists these."""
    return segment_bytes(2, 3, [small(1), small(2)], entries)


TAG_PREFIX = E_1[2]
# name, note, first and last position of the name, content
NEWER_SEGMENTS = [
    ("newer-version", "Format version 2 with other fields: the reader reports that "
     "an upgrade is needed.", 1, 1, canonical([2, "later"])),
    ("version-0", "Format version 0 is unknown too.", 1, 1, frame(0, 0)),
    ("version-2^63", "So is 2^63.", 1, 1, frame(0, 2**63)),
    *((name, note, 1, 1, content)
      for name, note, outcome, content in encryption.VERSION_CASES
      if outcome == "newer-version"),
]
INVALID_SEGMENTS = [
    ("another-last-position", "Position 1 under a name for 1 to 2.", 1, 2, AT_1),
    ("another-first-position", "Positions 2 to 3 under a name for 1 to 3.", 1, 3, AT_2),
    ("another-device", "It names device B.", 1, 1, frame(2, DEV_B)),
    ("another-graph", "It names another graph.", 1, 1, frame(1, OTHER_GRAPH.id)),
    ("version-text", "A format version that is text.", 1, 1, frame(0, "1")),
    ("position-text", "A position that is text.", 1, 1, frame(3, "1")),
    ("position-true", "A first position that is true, which some languages take for "
     "1.", 1, 1, frame(3, True)),
    ("last-position-true", "A last position that is true.", 1, 1, frame(4, True)),
    ("operation-not-bytes", "An operation that isn't in a byte string.", 1, 1,
     frame(6, [operation(add_node(N_A))])),
    ("operations-not-array", "One operation without the array.", 1, 1,
     frame(6, small(1))),
    ("list-not-array", "Element 5 is null.", 1, 1, frame(5, None)),
    ("list-unsorted-positions", "Element 5 is ascending.", 2, 3,
     listing([3, 3, TAG_PREFIX], [2, 2, TAG_PREFIX])),
    ("list-unsorted-tags", "Two entries of the same positions are ordered by their "
     "tag prefixes.", 1, 1, frame(5, AT_1_BOTH[::-1])),
    ("list-duplicate", "An entry is listed once.", 2, 3,
     listing([2, 2, TAG_PREFIX], [2, 2, TAG_PREFIX])),
    ("list-entry-first-0", "An entry whose first position is 0.", 2, 3,
     listing([0, 2, TAG_PREFIX])),
    ("list-entry-first-above-last", "An entry whose first position is above its "
     "last.", 2, 3, listing([3, 2, TAG_PREFIX])),
    ("list-entry-before-the-range", "An entry that starts before the segment.", 2, 3,
     listing([1, 2, TAG_PREFIX])),
    ("list-entry-after-the-range", "An entry that ends after the segment.", 2, 3,
     listing([3, 4, TAG_PREFIX])),
    ("list-entry-2^63", "Every integer of the frame is below 2^63.", 2, 3,
     listing([2, 2**63, TAG_PREFIX])),
    ("list-entry-two-elements", "An entry without a tag prefix.", 2, 3,
     listing([2, 2])),
    ("list-entry-four-elements", "An entry with another element.", 2, 3,
     listing([2, 2, TAG_PREFIX, 0])),
    ("list-entry-short-tag", "A tag prefix of 15 bytes.", 2, 3,
     listing([2, 2, TAG_PREFIX[:15]])),
    ("six-elements", "The operations are missing.", 1, 1,
     canonical([1, GRAPH.id, DEV_A, 1, 1, []])),
    ("eight-elements", "A segment that needs more elements takes a new format "
     "version.", 1, 1, canonical([1, GRAPH.id, DEV_A, 1, 1, [], [small(1)], None])),
    ("long-form-version", "The version in two bytes.", 1, 1,
     AT_1[:1] + b"\x18\x01" + AT_1[2:]),
    ("trailing-byte", "A byte after the array.", 1, 1, AT_1 + b"\x00"),
    ("cut", "The last byte is missing.", 1, 1, AT_1[:-1]),
    ("not-an-array", "A map.", 1, 1, canonical({0: 1})),
    ("graph-text", "A graph id that is text.", 1, 1, frame(1, "a" * 16)),
    ("graph-short", "A graph id of 15 bytes.", 1, 1, frame(1, GRAPH.id[:15])),
    ("device-text", "A device that is text.", 1, 1, frame(2, "a" * 16)),
    ("device-short", "A device of 15 bytes.", 1, 1, frame(2, DEV_A[:15])),
    ("last-position-text", "A last position that is text.", 1, 1, frame(4, "1")),
    ("depth-17", "Element 5 is nested too deep.", 1, 1, frame(5, nested(16))),
    *((name, note, 1, 1, content)
      for name, note, outcome, content in encryption.VERSION_CASES
      if outcome == "invalid"),
]


def lists_json(content):
    """Element 5, or None if it isn't an array of entries of the right types and
    with positions below 2^63."""
    try:
        lists = encryption.decode(content)[5]
    except (Malformed, KeyError, IndexError, TypeError):
        return None
    if type(lists) is not list or not all(map(is_entry, lists)):
        return None
    return [[first, last, tag.hex()] for first, last, tag in lists]


def segment_json(name, note, first, last, content, outcome):
    assert segment_outcome(content, DEV_A, first, last) == outcome, name
    return {"name": name, "note": note, "outcome": outcome, "device": DEV_A.hex(),
            "first": first, "last": last, "lists": lists_json(content),
            "objectName": encryption.segment_name(content, DEV_A, first, last)}


def operations_of_segment(changes, ids):
    if len(changes) > MANY_LISTED:
        length, = set(map(len, changes))
        return {"manyOperations": {"count": len(changes), "length": length,
                                   "idsSha256": sha256(b"".join(ids)).hex()}}
    return {"operations": [{"length": len(c), "sha256": sha256(c).hex(),
                            "id": i and i.hex()} for c, i in zip(changes, ids)]}


def segments_json():
    out = []
    for name, note, first, last, content, *runs in VALID_SEGMENTS:
        salt = encryption.salt("segment " + name)
        sealed = encryption.seal(GRAPH, encryption.SEGMENT, salt, content)
        changes = encryption.decode(content)[6]
        ids = [classify(c)[1] for c in changes]
        out.append({
            **segment_json(name, note, first, last, content, "valid"),
            **operations_of_segment(changes, ids),
            **bytes_json(content, *runs),
            "envelope": {"salt": salt.hex(), "length": len(sealed),
                         "sha256": sha256(sealed).hex()},
        })
    for outcome, listed in (("invalid", INVALID_SEGMENTS),
                            ("newer-version", NEWER_SEGMENTS)):
        for name, note, first, last, content in listed:
            out.append({**segment_json(name, note, first, last, content, outcome),
                        **bytes_json(content)})
    names = [v["name"] for v in out]
    assert len(set(names)) == len(names)
    return out


def main():
    check_change_ids()
    json.dump({
        "itemCap": ITEM_CAP,
        "graph": GRAPH.json(),
        "operations": operations_json(),
        "segments": segments_json(),
    }, sys.stdout, indent=1, ensure_ascii=False)
    print()


if __name__ == "__main__":
    main()
