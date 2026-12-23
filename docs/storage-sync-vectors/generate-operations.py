#!/usr/bin/env -S uv run --script
# /// script
# requires-python = ">=3.11"
# dependencies = ["cbor2==6.1.5", "cryptography==50.0.2"]
# ///
"""Generate operations.json, the test vectors of
docs/storage-sync-next/operations.md and of the segments in object-storage.md.

Independent of the Swift and Haskell implementations, which must reproduce
the bytes. Run: ./generate-operations.py > operations.json
"""

import hashlib
import importlib.util
import json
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

ITEM_CAP = 4 * 2**20 - 64 * 2**10
# Longer bytes are given in pieces.
MAX_HEX = 4_096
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
    return head(5, len(entries)) + b"".join(canonical(k) + canonical(v) for k, v in entries)


def nested(depth):
    """Arrays nested this deep around an integer."""
    return Encoded(b"\x81" * depth + b"\x00")


# --- Actions and operations --------------------------------------------------


def tags(*listed):
    return [list(t) for t in listed]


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


def operation(device, seq, *actions, wall=None, counter=0, extra=None):
    return {0: 1, 1: device, 2: seq, 3: WALL + seq if wall is None else wall,
            4: counter, 5: list(actions), **(extra or {})}


def tag_json(tag):
    return [tag[0].hex(), tag[1], tag[2]]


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
    return {"device": op[1].hex(), "seq": op[2], "wall": op[3], "counter": op[4],
            "import": op.get(6, False), "actions": [action_json(a) for a in op[5]]}


# --- Bytes in JSON -----------------------------------------------------------


def pattern(length):
    return (bytes(range(251)) * (length // 251 + 1))[:length]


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
    return {"pieces": pieces, "length": len(data), "sha256": sha256(data).hex()}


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
ADD_NODE_BYTES = canonical(add_node(N_A))

LARGEST_INTEGERS = operation(
    DEV_B, I63_MAX,
    remove_node(N_A, (DEV_A, 23, 24), (DEV_A, 255, 256), (DEV_A, 65535, 65536),
                (DEV_A, U32_MAX, 2**32), (DEV_A, I63_MAX, I63_MAX)),
    {0: 5, 1: N_A, 2: sha256(HELLO), 3: I63_MAX, 5: []},
    add_node(N_A, (I63_MAX, U32_MAX)),
    wall=I63_MAX, counter=U32_MAX)

VALID = [
    ("add-edge", "One add-edge. The label is a node.",
     operation(DEV_A, 1, add_edge(ORIGIN, MEMBER, N_A))),
    ("add-node", "One add-node without a time.", operation(DEV_A, 2, add_node(N_A))),
    ("add-node-time", "An add-node with the node's creation time.",
     operation(DEV_A, 3, add_node(N_A, (1500000000000, 7)))),
    ("add-node-time-later", "A time later than the operation's timestamp. It is "
     "valid, and readers clamp it.",
     operation(DEV_A, 4, add_node(N_A, (WALL * 2, U32_MAX)))),
    ("wall-before-1970", "The clock of a change can be negative.",
     operation(DEV_A, 7, add_node(N_A), wall=-1)),
    ("wall-smallest", "The smallest wall time, -2^63.",
     operation(DEV_A, 8, add_node(N_A), wall=-2**63)),
    ("add-node-time-before-1970", "The wall time of a node can be negative.",
     operation(DEV_A, 5, add_node(N_A, (-1, 0)))),
    ("add-node-file-modified", "An imported file with its creation and modification dates.",
     operation(DEV_A, 9, add_node(N_A, (1500000000000, 0), 1600000000000))),
    ("add-node-file-modified-smallest", "Without a creation time, the smallest "
     "modification date, -2^63.", operation(DEV_A, 10, add_node(N_A, modified=-2**63))),
    ("add-node-time-smallest", "The smallest wall time of a node, -2^63.",
     operation(DEV_A, 6, add_node(N_A, (-2**63, 0)))),
    ("remove-edge", "Two removed tags, ordered by the device's bytes.",
     operation(DEV_B, 7, remove_edge(ORIGIN, MEMBER, N_A, (DEV_A, 1, 0), (DEV_B, 3, 2)),
               counter=3)),
    ("remove-edge-no-tags", "An empty list of removed tags.",
     operation(DEV_B, 8, remove_edge(ORIGIN, MEMBER, N_A))),
    ("set-data-inline", "The 5 bytes \"hello\", carried inline.",
     operation(DEV_A, 5, set_data(N_A, HELLO))),
    ("set-data-by-hash", "The operation of set-data-inline without its content. "
     "The bytes differ, so these are two different operations with one id, "
     "which every comparison reports.",
     operation(DEV_A, 5, set_data(N_A, HELLO, inline=False))),
    ("set-data-empty", "Content of 0 bytes, inline. It isn't a deletion.",
     operation(DEV_A, 6, set_data(N_A, b""))),
    ("set-data-inline-over-1-KiB", "Inline content longer than writers put inline.",
     operation(DEV_A, 7, set_data(N_A, pattern(1025)))),
    ("set-data-deletion", "A null hash, which replaces a version.",
     operation(DEV_A, 8, set_data(N_A, None, (DEV_A, 5, 0)))),
    ("set-data-replaces", "Versions of two devices. The last tag is of an "
     "operation that may never arrive.",
     operation(DEV_A, 9, set_data(
         N_A, HELLO, (DEV_A, 5, 0), (DEV_A, 5, 10), (DEV_A, 6, 0), (DEV_B, 99, 1)))),
    ("replaces-version-of-another-node", "The second set-data replaces the "
     "version that the first one writes to another node. This is tolerated.",
     operation(DEV_A, 10, set_data(N_A, HELLO),
               set_data(N_Z, b"other", (DEV_A, 10, 0)))),
    ("canonically-equivalent-texts", "Two label texts that differ only in "
     "normalization: two contents with two hashes.",
     operation(DEV_A, 11, set_data(N_A, CAFE_NFC), set_data(N_Z, CAFE_NFD))),
    ("delete-node", "The edges of a node, its data and the node.",
     operation(DEV_A, 12,
               remove_edge(N_A, LABEL, N_Z, (DEV_A, 2, 1)),
               remove_edge(ORIGIN, MEMBER, N_A, (DEV_A, 1, 0), (DEV_A, 1, 4),
                           (DEV_A, 2, 0), (DEV_B, 5, 0)),
               set_data(N_A, None, (DEV_A, 5, 0)),
               remove_node(N_A, (DEV_A, 2, 0)))),
    ("removes-its-own-add", "An action that removes a tag which an earlier "
     "action of the same operation added.",
     operation(DEV_A, 13, add_node(N_A), remove_node(N_A, (DEV_A, 13, 0)))),
    ("tag-seq-0", "No operation has seq 0, but a list may name a tag that never "
     "appears.", operation(DEV_A, 19, remove_node(N_A, (DEV_A, 0, 0)))),
    ("no-actions", "Valid, though no writer writes it.", operation(DEV_A, 14)),
    ("import", "An import, with key 6.",
     operation(DEV_A, 15, add_node(N_A, (0, 0)), set_data(N_A, HELLO), extra={6: True})),
    ("largest-integers", "Every integer at its largest, and tags at each "
     "width of their integers.", LARGEST_INTEGERS),
]

# Operations larger than the item cap: name, note, operation, long parts.
LARGE_VALID = [
    ("action-at-item-cap", "A set-data whose encoding has exactly 4,128,768 bytes.",
     operation(DEV_A, 16, SET_AT_CAP), [pattern_run(AT_CAP)]),
    ("large-import", "An import of three actions of which two are at the item cap.",
     operation(DEV_A, 17, SET_AT_CAP, add_node(N_Z, (1500000000000, 0)), SET_AT_CAP,
               extra={6: True}),
     [pattern_run(AT_CAP), pattern_run(AT_CAP)]),
]


def valid_json():
    out = []
    for name, note, op in VALID:
        data = canonical(op)
        assert data == cbor2.dumps(op, canonical=True), name
        out.append({"name": name, "note": note, "outcome": "valid",
                    "operation": operation_json(op), **bytes_json(data)})
    for name, note, op, runs in LARGE_VALID:
        out.append({"name": name, "note": note, "outcome": "valid",
                    "operation": operation_json(op), **bytes_json(canonical(op), runs)})
    return out


# --- Operations that wait for an upgrade -------------------------------------


def with_fields(seq=20, **changes):
    """A valid operation with fields replaced: k3=0 sets key 3 to 0."""
    op = operation(DEV_A, seq, add_node(N_A))
    for key, value in changes.items():
        op[int(key[1:])] = value
    return op


def with_actions(*actions):
    return operation(DEV_A, 20, *actions)


# name, note, format version, operation, long parts
WAITING = [
    ("version-2", "Format version 2 with another key.", 2,
     {0: 2, 1: DEV_A, 2: 20, 3: WALL, 4: 0, 5: [], 9: "later"}, []),
    ("version-2-other-types", "Format version 2 with values that version 1 "
     "refuses under its own keys.", 2,
     {0: 2, 1: DEV_B, 2: 4, 3: -5, 4: floating(1.5), 5: True,
      6: cbor2.CBORTag(42, [b"x"]), 7: U64_MAX, "text": cbor2.undefined}, []),
    ("version-0", "Format version 0, which nothing defines.", 0,
     {0: 0, 1: DEV_A, 2: 1}, []),
    ("version-largest", "Format version 2^64 - 1.", U64_MAX,
     {0: U64_MAX, 1: DEV_A, 2: 1}, []),
    ("kind-0", "The reserved action kind.", 1, with_actions({0: 0}), []),
    ("kind-unknown", "Kind 99 between two known actions, which wait too.", 1,
     with_actions(add_node(N_Q), {0: 99, 1: N_Q, 2: [1, 2, 3], 3: None},
                  add_edge(N_Q, LABEL, N_Q)), []),
    ("kind-largest", "Kind 2^63 - 1.", 1, with_actions({0: I63_MAX}), []),
    ("key-in-operation", "Key 7 of the operation.", 1, with_fields(k7=0), []),
    ("key-in-action", "Key 4 of an add-edge. Other kinds have a key 4, but this "
     "one doesn't.", 1, with_actions({**add_edge(N_A, LABEL, N_Z), 4: []}), []),
    ("key-in-set-data", "Key 6 of a set-data.", 1,
     with_actions({**set_data(N_A, HELLO), 6: True}), []),
    ("keys-of-other-types", "Keys that aren't unsigned integers. They sort by "
     "the bytes of their encodings.", 1,
     with_actions({**add_node(N_A), "note": "text key"}) | {"later": 1, -1: 2}, []),
    ("values-of-other-types", "Values of every type under unknown keys.", 1,
     with_actions({**add_node(N_A), 9: -1, 7: floating(1.5), 8: True}) | {
         7: -(2**64), 8: floating(100000.0), 9: floating(1.1), 10: cbor2.undefined,
         11: cbor2.CBORTag(1, WALL), 12: {"text key": 1, 2: [None, True]}, 13: U64_MAX,
         14: cbor2.CBORSimpleValue(32), 15: Encoded(bytes.fromhex("f97c01"))}, []),
    ("unknown-key-with-invalid-field", "The wall time is a float, but unknown "
     "things are decided first.", 1,
     with_actions({**add_node(N_A), 9: "later"}) | {3: floating(1.0)}, []),
    ("unknown-key-with-invalid-action", "Its action isn't a map.", 1,
     with_fields(k5=[[3, N_A]], k7=0), []),
    ("unknown-kind-with-invalid-action", "The add-node before it has no node.", 1,
     with_actions({0: 3}, {0: 99}), []),
    ("unknown-key-without-kind", "Without a kind, the keys that no action uses "
     "are unknown.", 1, with_actions({1: N_A, 9: 0}), []),
    ("unknown-key-with-text-kind", "The same with a malformed kind.", 1,
     with_actions({0: "3", 1: N_A, 9: 0}), []),
    ("unknown-key-with-missing-fields", "Only the permanent keys and an unknown "
     "one.", 1, {0: 1, 1: DEV_A, 2: 20, 7: 0}, []),
    ("depth-16", "The deepest nesting allowed, under an unknown key: 15 arrays "
     "in the operation's map.", 1, with_fields(k7=nested(15)), []),
    ("value-at-item-cap", "A byte string under an unknown key whose encoding has "
     "exactly 4,128,768 bytes.", 1, with_fields(k7=pattern(ITEM_CAP - 5)),
     [pattern_run(ITEM_CAP - 5)]),
    ("key-at-item-cap", "An unknown key of that size.", 1,
     with_fields() | {pattern(ITEM_CAP - 5): 0}, [pattern_run(ITEM_CAP - 5)]),
    ("array-over-item-cap", "An array under an unknown key, with more elements "
     "than the item cap has bytes. Only its elements are items.", 1,
     with_fields(k7=Encoded(head(4, MANY) + b"\x00" * MANY)),
     [repeat_run(b"\x00", MANY)]),
]


def waiting_json():
    return [{"name": name, "note": note, "outcome": "waits", "version": version,
             "device": op[1].hex(), "seq": op[2], **bytes_json(canonical(op), runs)}
            for name, note, version, op, runs in WAITING]


# --- Invalid operations ------------------------------------------------------


def without(value, key):
    return {k: v for k, v in value.items() if k != key}


INLINE = set_data(N_A, HELLO)
BY_HASH = set_data(N_A, HELLO, inline=False)
DELETION = set_data(N_A, None)

INVALID = [
    ("wall-missing", "No wall time.", without(with_fields(), 3)),
    ("wall-2^63", "Every integer is below 2^63.", with_fields(k3=2**63)),
    ("wall-below-smallest", "The wall time is below -2^63.", with_fields(k3=-2**63 - 1)),
    ("counter-negative", "A known field that holds a negative integer.", with_fields(k4=-1)),
    ("wall-float", "A known field that holds a float.", with_fields(k3=floating(1.0))),
    ("wall-tagged", "A known field that holds a tag.",
     with_fields(k3=cbor2.CBORTag(1, WALL))),
    ("counter-2^32", "The counter is below 2^32.", with_fields(k4=2**32)),
    ("counter-false", "A known field that holds false.", with_fields(k4=False)),
    ("actions-missing", "No actions.", without(with_fields(), 5)),
    ("actions-not-array", "The actions are a map.", with_fields(k5=add_node(N_A))),
    ("import-false", "A second encoding of an operation that isn't an import.",
     with_fields(k6=False)),
    ("import-1", "The import flag is only ever true.", with_fields(k6=1)),
    ("import-null", "As above.", with_fields(k6=None)),
    ("import-array", "As above.", with_fields(k6=[True])),
    ("action-not-map", "An action that is an array.", with_fields(k5=[[3, N_A]])),
    ("kind-missing", "An action without a kind.", with_actions({1: N_A})),
    ("kind-missing-other-keys", "Without a kind, the keys that some action uses "
     "aren't unknown.", with_actions({1: N_A, 2: N_A, 3: N_A, 4: [], 5: []})),
    ("kind-missing-key-6", "An action without a kind. Key 6 is known, since an "
     "add-node has it, so the operation doesn't wait.",
     with_actions({1: N_A, 6: WALL})),
    ("kind-text", "A kind that is text.", with_actions({0: "3", 1: N_A})),
    ("kind-2^63", "No kind is 2^63 or more, known or not.", with_actions({0: 2**63})),
    ("edge-label-text", "The label is text, not a node.",
     with_actions(add_edge(N_A, "next to", N_Z))),
    ("edge-label-missing", "An add-edge without a label.",
     with_actions(without(add_edge(N_A, LABEL, N_Z), 2))),
    ("edge-source-bytes", "A node id as a byte string.",
     with_actions(add_edge(N_A.encode(), LABEL, N_Z))),
    ("node-too-short", "A node id of 11 characters.", with_actions(add_node(N_A[:11]))),
    ("node-too-long", "A node id of 13 characters.", with_actions(add_node(N_A + "x"))),
    ("node-not-base62", "A node id with a hyphen.",
     with_actions(add_node(N_A[:11] + "-"))),
    ("node-not-ascii", "A node id of 12 characters and 13 bytes.",
     with_actions(add_node(N_A[:11] + chr(0xE9)))),
    ("time-not-array", "A creation time that is an integer.",
     with_actions({**add_node(N_A), 5: WALL})),
    ("time-one-element", "A creation time without a counter.",
     with_actions(add_node(N_A, (WALL,)))),
    ("time-three-elements", "A creation time with a device.",
     with_actions(add_node(N_A, (WALL, 0, DEV_A)))),
    ("time-counter-2^32", "The counter is below 2^32 here too.",
     with_actions(add_node(N_A, (WALL, 2**32)))),
    ("time-below-smallest", "The wall time is below -2^63.",
     with_actions(add_node(N_A, (-2**63 - 1, 0)))),
    ("time-too-large", "The wall time is below 2^63 here too.",
     with_actions(add_node(N_A, (2**63, 0)))),
    ("time-null", "An unknown time is left out, not null.",
     with_actions({**add_node(N_A), 5: None})),
    ("file-modified-array", "A file's modification date with a counter.",
     with_actions(add_node(N_A, modified=[WALL, 0]))),
    ("file-modified-null", "An unknown date is left out, not null.",
     with_actions({**add_node(N_A), 6: None})),
    ("file-modified-below-smallest", "It is a wall time.",
     with_actions(add_node(N_A, modified=-2**63 - 1))),
    ("file-modified-too-large", "It is below 2^63.",
     with_actions(add_node(N_A, modified=2**63))),
    ("removed-missing", "A remove-node without removed tags.",
     with_actions(without(remove_node(N_A), 4))),
    ("removed-unsorted-device", "Tags are ordered by the device's bytes.",
     with_actions(remove_node(N_A, (DEV_B, 1, 0), (DEV_A, 1, 0)))),
    ("removed-unsorted-seq", "Then by seq.",
     with_actions(remove_node(N_A, (DEV_A, 256, 0), (DEV_A, 24, 0)))),
    ("removed-unsorted-index", "Then by index.",
     with_actions(remove_edge(N_A, LABEL, N_Z, (DEV_A, 1, 2), (DEV_A, 1, 1)))),
    ("removed-duplicate", "A tag is listed once.",
     with_actions(remove_node(N_A, (DEV_A, 1, 0), (DEV_A, 1, 0)))),
    ("tag-two-elements", "A tag without an index.",
     with_actions(remove_node(N_A, (DEV_A, 1)))),
    ("tag-four-elements", "A tag with another element.",
     with_actions(remove_node(N_A, (DEV_A, 1, 0, 0)))),
    ("tag-short-device", "A device of 15 bytes.",
     with_actions(remove_node(N_A, (DEV_A[:15], 1, 0)))),
    ("tag-seq-2^63", "The seq of a tag.", with_actions(remove_node(N_A, (DEV_A, 2**63, 0)))),
    ("tag-index-2^63", "The index of a tag.",
     with_actions(remove_node(N_A, (DEV_A, 1, 2**63)))),
    ("replaces-missing", "Replaces is present also when it is empty.",
     with_actions(without(BY_HASH, 5))),
    ("replaces-unsorted", "Its order is that of removed tags.",
     with_actions(set_data(N_A, HELLO, (DEV_A, 2, 0), (DEV_A, 1, 0)))),
    ("hash-missing", "Neither a hash nor null.", with_actions(without(BY_HASH, 2))),
    ("hash-short", "A hash of 31 bytes.", with_actions({**BY_HASH, 2: sha256(HELLO)[:31]})),
    ("size-missing", "A hash without a size.", with_actions(without(BY_HASH, 3))),
    ("size-2^63", "The size of a content.", with_actions({**BY_HASH, 3: 2**63})),
    ("deletion-with-size", "A size without a hash.", with_actions({**DELETION, 3: 0})),
    ("deletion-with-inline", "Inline content without a hash.",
     with_actions({**DELETION, 4: b""})),
    ("inline-other-hash", "Inline content of the right size whose hash is another.",
     with_actions({**INLINE, 4: b"jello"})),
    ("inline-other-size", "Inline content with the right hash and another size.",
     with_actions({**INLINE, 3: 6})),
    ("inline-text", "Inline content as text.", with_actions({**INLINE, 4: "hello"})),
    ("invalid-after-valid", "One invalid action makes the whole operation invalid.",
     with_actions(add_node(N_A), add_node("a"))),
    ("more-actions-than-window-bytes", "4,128,769 actions that are integers. The "
     "item cap doesn't limit the count of an action array, so the operation has "
     "an identity.", with_fields(k5=Encoded(head(4, MANY) + b"\x00" * MANY))),
]


def invalid_json():
    return [{"name": name, "note": note, "outcome": "invalid", "device": op[1].hex(),
             "seq": op[2],
             **bytes_json(canonical(op),
                          [repeat_run(b"\x00", MANY)] if name.startswith("more-") else ())}
            for name, note, op in INVALID]


# --- Operations without an identity ------------------------------------------

VALID_BYTES = canonical(with_fields())
NO_ACTIONS = {0: 1, 1: DEV_A, 2: 1, 3: 0, 4: 0}

# name, note, bytes, long parts
NO_IDENTITY = [
    ("not-a-map", "An array.", canonical([1, DEV_A, 1]), []),
    ("version-missing", "No format version.", canonical(without(with_fields(), 0)), []),
    ("version-text", "A format version that is text.", canonical(with_fields(k0="1")), []),
    ("device-short", "A device of 15 bytes.", canonical(with_fields(k1=DEV_A[:15])), []),
    ("device-text", "A device that is text.", canonical(with_fields(k1=N_A + "abcd")), []),
    ("seq-missing", "No seq.", canonical(without(with_fields(), 2)), []),
    ("seq-0", "Seqs start at 1.", canonical(with_fields(k2=0)), []),
    ("seq-2^63", "Seqs are below 2^63.", canonical(with_fields(k2=2**63)), []),
    ("seq-tagged", "A seq in a tag.", canonical(with_fields(k2=cbor2.CBORTag(1, 1))), []),
    ("seq-2^63-other-version", "Also in a version that the reader doesn't know.",
     canonical({0: 2, 1: DEV_A, 2: 2**63}), []),
    ("empty", "No bytes.", b"", []),
    ("trailing-byte", "A byte after a valid operation.", VALID_BYTES + b"\x00", []),
    ("cut", "A valid operation without its last byte.", VALID_BYTES[:-1], []),
    ("unsorted-keys", "Key 1 before key 0.",
     unsorted_map((1, DEV_A), (0, 2), (2, 1)), []),
    ("duplicate-key", "Key 2 twice.",
     unsorted_map((0, 2), (1, DEV_A), (2, 1), (2, 1)), []),
    ("indefinite-map", "A map of indefinite length.",
     b"\xbf" + VALID_BYTES[1:] + b"\xff", []),
    ("indefinite-actions", "An action array of indefinite length.",
     canonical(NO_ACTIONS | {5: Encoded(b"\x9f\xff")}), []),
    ("long-form-action-count", "An action count in more bytes than it needs.",
     canonical(NO_ACTIONS | {5: Encoded(b"\x98\x00")}), []),
    ("depth-17", "An unknown key nested one level too deep.",
     canonical(with_fields(k7=nested(16))), []),
    ("action-count-too-large", "2^40 actions are announced and one follows.",
     canonical(with_fields(k5=Encoded(head(4, 2**40) + ADD_NODE_BYTES))), []),
    ("count-in-item-too-large", "An array inside a value announces 2^40 elements.",
     canonical(with_fields(k7={0: Encoded(head(4, 2**40) + b"\x00")})), []),
    ("action-over-item-cap", "An action one byte longer than the item cap.",
     canonical(operation(DEV_A, 16, SET_OVER_CAP)), [pattern_run(AT_CAP + 1)]),
    ("value-over-item-cap", "The same for a value under an unknown key.",
     canonical(with_fields(k7=pattern(ITEM_CAP - 4))), [pattern_run(ITEM_CAP - 4)]),
    ("map-over-item-cap", "A map is one item, whatever its entries.",
     canonical(with_fields(k7={0: pattern(2**21), 1: pattern(2**21)})),
     [pattern_run(2**21)] * 2),
    ("key-over-item-cap", "The same for a key.",
     canonical(with_fields() | {pattern(ITEM_CAP - 4): 0}), [pattern_run(ITEM_CAP - 4)]),
    ("item-over-cap-other-version", "The item cap holds in every format version.",
     canonical({0: 2, 1: DEV_A, 2: 1, 3: pattern(ITEM_CAP - 4)}),
     [pattern_run(ITEM_CAP - 4)]),
]


def no_identity_json():
    return [{"name": name, "note": note, "outcome": "no-identity", **bytes_json(data, runs)}
            for name, note, data, runs in NO_IDENTITY]


# --- Segments ----------------------------------------------------------------


def small(device, seq):
    return canonical(operation(device, seq, add_node(N_A)))


def segment_bytes(device, start, end, operations, graph=GRAPH, version=1):
    return canonical([version, graph.id, device, start, end, list(operations)])


LARGE_OP = canonical(operation(DEV_A, 1, SET_AT_CAP, SET_AT_CAP))
HALF = 1_500_000
HALVES = [canonical(operation(DEV_A, seq, set_data(N_A, pattern(HALF)))) for seq in (1, 2, 3)]

SEGMENTS = [
    # name, note, device, start, operations, long parts
    ("one-operation", "A segment of one operation.", DEV_A, 1, [small(DEV_A, 1)], []),
    ("three-operations", "Operations 7 to 9.", DEV_B, 7,
     [small(DEV_B, seq) for seq in (7, 8, 9)], []),
    ("largest-seq", "Seq 2^63 - 1.", DEV_B, I63_MAX, [canonical(LARGEST_INTEGERS)], []),
    ("operations-that-dont-apply", "One of an unknown version, one with an "
     "unknown key and an invalid one. They have identities, so the segment is "
     "valid, and a merge copies their bytes.", DEV_A, 19,
     [canonical({0: 2, 1: DEV_A, 2: 19, 7: "later"}),
      canonical(with_fields(seq=20, k7=0)),
      canonical(with_fields(seq=21, k4=2**32))], []),
    ("large-operation", "An operation of two actions at the item cap, alone.",
     DEV_A, 1, [LARGE_OP], [pattern_run(AT_CAP)] * 2),
    ("over-4-MiB", "Three operations over 4 MiB together. Writers don't write "
     "it, but it is valid.", DEV_A, 1, HALVES, [pattern_run(HALF)] * 3),
]


def segments_json():
    out = []
    for name, note, device, start, operations, runs in SEGMENTS:
        end = start + len(operations) - 1
        content = segment_bytes(device, start, end, operations)
        salt = encryption.salt("segment " + name)
        sealed = encryption.seal(GRAPH, encryption.SEGMENT, salt, content)
        out.append({
            "name": name, "note": note, "outcome": "valid", "device": device.hex(),
            "seqStart": start, "seqEnd": end,
            "operations": [{"length": len(op), "sha256": sha256(op).hex()}
                           for op in operations],
            "objectName": encryption.segment_name(content, device, start, end),
            **bytes_json(content, runs),
            "envelope": {"salt": salt.hex(), "length": len(sealed),
                         "sha256": sha256(sealed).hex()},
        })
    return out


def refused(name, note, content, device=DEV_A, start=1, end=1, outcome="invalid"):
    return {"name": name, "note": note, "outcome": outcome, "device": device.hex(),
            "seqStart": start, "seqEnd": end,
            "objectName": encryption.segment_name(content, device, start, end),
            **bytes_json(content)}


def refused_segments_json():
    one, two = small(DEV_A, 1), small(DEV_A, 2)
    good = segment_bytes(DEV_A, 1, 1, [one])
    return [
        refused("too-few-operations", "Seqs 1 to 3 with two operations.",
                segment_bytes(DEV_A, 1, 3, [one, two]), end=3),
        refused("too-many-operations", "Seq 1 with two operations.",
                segment_bytes(DEV_A, 1, 1, [one, two])),
        refused("operation-of-another-seq", "Seqs 1 and 3.",
                segment_bytes(DEV_A, 1, 2, [one, small(DEV_A, 3)]), end=2),
        refused("operations-out-of-order", "Seqs 2 and 1.",
                segment_bytes(DEV_A, 1, 2, [two, one]), end=2),
        refused("operation-of-another-device", "An operation of device B.",
                segment_bytes(DEV_A, 1, 1, [small(DEV_B, 1)])),
        refused("operation-without-identity", "An operation that is an array.",
                segment_bytes(DEV_A, 1, 1, [canonical([1, DEV_A, 1])])),
        refused("operation-not-bytes", "An operation that isn't in a byte string.",
                segment_bytes(DEV_A, 1, 1, [with_fields(seq=1)])),
        refused("range-of-another-name", "Seq 1 under a name for 1 to 2.", good, end=2),
        refused("device-of-another-name", "Under a name of device B.", good, device=DEV_B),
        refused("another-graph", "It names another graph.",
                segment_bytes(DEV_A, 1, 1, [one], graph=OTHER_GRAPH)),
        refused("seq-2^63", "A seq that is too large.",
                segment_bytes(DEV_A, 2**63, 2**63, [one]), start=2**63, end=2**63),
        refused("version-2^63", "A format version of 2^63 isn't a later one.",
                segment_bytes(DEV_A, 1, 1, [one], version=2**63)),
        refused("five-elements", "The operations are missing.",
                canonical([1, GRAPH.id, DEV_A, 1, 1])),
        refused("seven-elements", "A segment that needs more elements takes a new "
                "format version.",
                canonical([1, GRAPH.id, DEV_A, 1, 1, [one], None])),
        refused("trailing-byte", "A byte after the array.", good + b"\x00"),
        refused("cut", "The last byte is missing.", good[:-1]),
        refused("not-an-array", "A map.", canonical({0: 1})),
        refused("newer-version", "Format version 2 with other fields: the reader "
                "reports that an upgrade is needed.",
                canonical([2, "later"]), outcome="newer-version"),
    ]


def main():
    json.dump({
        "itemCap": ITEM_CAP,
        "graph": GRAPH.json(),
        "operations": valid_json() + waiting_json() + invalid_json() + no_identity_json(),
        "segments": segments_json() + refused_segments_json(),
    }, sys.stdout, indent=1, ensure_ascii=False)
    print()


if __name__ == "__main__":
    main()
