#!/usr/bin/env -S uv run --script
# /// script
# requires-python = ">=3.11"
# dependencies = ["cbor2==6.1.5", "blake3==1.0.11"]
# ///
"""Generate vectors.json, the shared test vectors of docs/storage-sync.md.

The bytes come from cbor2's canonical encoder and the Rust BLAKE3 bindings,
independent of both the Swift and the Haskell implementations, which must
reproduce them. Run: ./generate.py > vectors.json
"""

import json
import sys

import blake3
import cbor2

DEV_A = bytes.fromhex("00112233445566778899aabbccddeeff")
DEV_B = bytes.fromhex("f0e1d2c3b4a5968778695a4b3c2d1e0f")
GRAPH = bytes.fromhex("6772617068206964206578616d706c65")
U64_MAX = 2**64 - 1
U32_MAX = 2**32 - 1
MAX_DRIFT = 60_000

HASH_HELLO = blake3.blake3(b"hello").digest()


class Float:
    """A float that is encoded with exactly these bytes (head included)."""

    def __init__(self, value):
        self.encoding = cbor2.dumps(value, canonical=True)
        assert self.encoding[0] in (0xF9, 0xFA, 0xFB)


def head(major, n):
    if n < 24:
        return bytes([major << 5 | n])
    for info, width in ((24, 1), (25, 2), (26, 4), (27, 8)):
        if n < 1 << (8 * width):
            return bytes([major << 5 | info]) + n.to_bytes(width, "big")
    raise ValueError(n)


def canonical(value):
    """The deterministic encoding of RFC 8949 section 4.2.1.

    Scalars come from cbor2's canonical encoder. Maps are sorted here by the
    bytewise order of their encoded keys, which section 4.2.1 requires:
    cbor2 sorts keys of different lengths shortest first (the older RFC 7049
    order), which differs for keys of mixed types.
    """
    if isinstance(value, Float):
        return value.encoding
    if isinstance(value, list):
        return head(4, len(value)) + b"".join(canonical(v) for v in value)
    if isinstance(value, dict):
        entries = sorted((canonical(k), canonical(v)) for k, v in value.items())
        keys = [k for k, _ in entries]
        assert len(set(keys)) == len(keys)
        return head(5, len(value)) + b"".join(k + v for k, v in entries)
    if isinstance(value, cbor2.CBORTag):
        return head(6, value.tag) + canonical(value.value)
    return cbor2.dumps(value, canonical=True)


# --- CBOR values in JSON -------------------------------------------------
# {"uint": n} | {"negative": n} (the integer -1-n) | {"bytes": hex}
# | {"text": s} | {"array": [...]} | {"map": [[key, value], ...]}
# | {"tag": n, "value": v} | {"simple": n} | {"float16": hex}
# | {"float32": hex} | {"float64": hex} | null
# A map key is a JSON number for an unsigned integer and the tagged form
# otherwise.


def cbor_json(value):
    if value is None:
        return None
    if value is True:
        return {"simple": 21}
    if value is False:
        return {"simple": 20}
    if value is cbor2.undefined:
        return {"simple": 23}
    if isinstance(value, cbor2.CBORSimpleValue):
        return {"simple": value.value}
    if isinstance(value, int):
        assert -(2**64) <= value <= U64_MAX
        return {"uint": value} if value >= 0 else {"negative": -1 - value}
    if isinstance(value, bytes):
        return {"bytes": value.hex()}
    if isinstance(value, str):
        return {"text": value}
    if isinstance(value, Float):
        width = {0xF9: "float16", 0xFA: "float32", 0xFB: "float64"}[value.encoding[0]]
        return {width: value.encoding[1:].hex()}
    if isinstance(value, cbor2.CBORTag):
        return {"tag": value.tag, "value": cbor_json(value.value)}
    if isinstance(value, list):
        return {"array": [cbor_json(v) for v in value]}
    if isinstance(value, dict):
        return {"map": [[key_json(k), cbor_json(v)] for k, v in sorted_items(value)]}
    raise TypeError(value)


def key_json(key):
    if isinstance(key, int) and not isinstance(key, bool) and key >= 0:
        return key
    return cbor_json(key)


def sorted_items(mapping):
    return sorted(mapping.items(), key=lambda kv: canonical(kv[0]))


# --- Operations ------------------------------------------------------------


def tag_value(tag):
    device, seq, index = tag
    return [device, seq, index]


def tag_json(tag):
    device, seq, index = tag
    return [device.hex(), seq, index]


def action(kind, extra=None, **fields):
    """Structured action: kind plus named fields, plus unknown keys."""
    return {"kind": kind, "fields": fields, "extra": extra or {}}


def action_value(a):
    kind, f = a["kind"], a["fields"]
    m = {0: kind}
    if kind in (1, 2):
        m[1], m[2], m[3] = f["source"], f["label"], f["sink"]
    if kind in (3, 4, 5):
        m[1] = f["node"]
    if kind in (2, 4):
        m[4] = [tag_value(t) for t in f["removed"]]
    if kind == 5:
        if f["hash"] is None:
            m[2] = None
        else:
            m[2] = f["hash"]
            m[3] = f["size"]
    for k, v in a["extra"].items():
        assert k not in m
        m[k] = v
    return m


def action_json(a):
    kind, f = a["kind"], a["fields"]
    out = {"kind": kind}
    for name in ("source", "label", "sink", "node"):
        if name in f:
            out[name] = f[name]
    if "removed" in f:
        out["removed"] = [tag_json(t) for t in f["removed"]]
    if kind == 5:
        out["hash"] = None if f["hash"] is None else f["hash"].hex()
        if f["hash"] is not None:
            out["size"] = f["size"]
    if a["extra"]:
        out["extra"] = [[key_json(k), cbor_json(v)] for k, v in sorted_items(a["extra"])]
    return out


def operation_value(op):
    m = {
        0: 1,
        1: op["device"],
        2: op["seq"],
        3: op["wall"],
        4: op["counter"],
        5: [action_value(a) for a in op["actions"]],
    }
    for k, v in op.get("extra", {}).items():
        assert k not in m
        m[k] = v
    return m


def operation_json(op):
    out = {
        "version": 1,
        "device": op["device"].hex(),
        "seq": op["seq"],
        "wall": op["wall"],
        "counter": op["counter"],
        "actions": [action_json(a) for a in op["actions"]],
    }
    if op.get("extra"):
        out["extra"] = [[key_json(k), cbor_json(v)] for k, v in sorted_items(op["extra"])]
    return out


def op(device, seq, wall, counter, actions, extra=None):
    return {
        "device": device,
        "seq": seq,
        "wall": wall,
        "counter": counter,
        "actions": actions,
        "extra": extra or {},
    }


# Node ids (NIDs) in operations: 12 base62 characters.
ORIGIN = "000000000000"
N_A = "Ab3dEf6hIj9L"
N_Z = "Zz9yXx8wVv7U"
N_P = "pbYxBO6fzBQV"
N_Q = "Qq1wEe2rTt3Y"
N_U = "Uu4iOo5pAa6S"
N_X = "Xx0aBb1cCc2d"
N_Y = "Yy3eDd4fEe5g"

I63_MAX = 2**63 - 1

OPERATIONS = [
    (
        "add-edge",
        "A single add-edge action.",
        op(DEV_A, 1, 1760000000000, 0, [
            action(1, source=ORIGIN, label="tags", sink=N_P),
        ]),
    ),
    (
        "add-node",
        "A single add-node action.",
        op(DEV_A, 2, 1760000000001, 0, [action(3, node=N_A)]),
    ),
    (
        "remove-edge",
        "Remove-edge listing two observed tags from two devices, sorted by "
        "device bytes.",
        op(DEV_B, 7, 1760000000500, 3, [
            action(2, source=ORIGIN, label="tags", sink=N_P,
                   removed=[(DEV_A, 1, 0), (DEV_B, 3, 2)]),
        ]),
    ),
    (
        "remove-edge-no-tags",
        "Remove-edge with an empty removed-tags array and an empty label.",
        op(DEV_B, 8, 1760000000500, 4, [
            action(2, source=N_X, label="", sink=N_Y, removed=[]),
        ]),
    ),
    (
        "delete-node",
        "Deleting a node: remove incident edges, its node tag, and its data. "
        "Removed tags are sorted by (device, seq, index).",
        op(DEV_A, 3, 1760000001000, 0, [
            action(2, source=N_A, label="next", sink=N_Z, removed=[(DEV_A, 2, 1)]),
            action(2, source=ORIGIN, label="", sink=N_A,
                   removed=[(DEV_A, 1, 4), (DEV_A, 1, 5), (DEV_A, 2, 0), (DEV_B, 5, 0)]),
            action(4, node=N_A, removed=[(DEV_A, 2, 0)]),
            action(5, node=N_A, hash=None),
        ]),
    ),
    (
        "set-data",
        "Set data to the BLAKE3 hash of the 5 bytes \"hello\".",
        op(DEV_A, 4, 1760000002000, 0, [
            action(5, node=N_A, hash=HASH_HELLO, size=5),
        ]),
    ),
    (
        "set-data-null",
        "Remove a node's data: hash null, size absent.",
        op(DEV_A, 5, 1760000002000, 1, [action(5, node=N_A, hash=None)]),
    ),
    (
        "every-kind",
        "One action of every kind in a single operation.",
        op(DEV_B, 1, 1760000003000, 0, [
            action(3, node=N_Q),
            action(1, source=N_Q, label="name", sink=N_U),
            action(5, node=N_U, hash=HASH_HELLO, size=5),
            action(2, source=N_X, label="y", sink=N_Y, removed=[(DEV_A, 9, 0)]),
            action(4, node=N_X, removed=[(DEV_A, 9, 1)]),
        ]),
    ),
    (
        "empty-actions",
        "An operation with no actions (valid, though writers never produce it).",
        op(DEV_A, 6, 0, 0, []),
    ),
    (
        "unicode-text",
        "Labels are arbitrary Unicode text (except U+0000).",
        op(DEV_A, 7, 1760000004000, 0, [
            action(1, source=N_A, label="café → \U0001f600", sink=N_Z),
        ]),
    ),
    (
        "nfc-nfd-labels",
        "Two edges whose labels are canonically equivalent but different code "
        "points (\"café\" precomposed, then with a combining acute accent). "
        "They are two different edges: text is compared exactly.",
        op(DEV_A, 12, 1760000004002, 0, [
            action(1, source=N_A, label="café", sink=N_Z),
            action(1, source=N_A, label="café", sink=N_Z),
        ]),
    ),
    (
        "long-label",
        "A text string of 300 bytes (two-byte length argument).",
        op(DEV_A, 8, 1760000004001, 0, [
            action(1, source=N_A, label="l" * 300, sink=N_Z),
        ]),
    ),
    (
        "boundary-uints",
        "The largest values: wall, seq, tag fields and size 2^63-1 (every "
        "unsigned integer is below 2^63), counter 2^32-1, and tag fields at "
        "each argument width.",
        op(DEV_B, I63_MAX, I63_MAX, U32_MAX, [
            action(2, source=N_X, label="b", sink=N_Y, removed=[
                (DEV_A, 23, 24), (DEV_A, 255, 256), (DEV_A, 65535, 65536),
                (DEV_A, U32_MAX, 2**32), (DEV_A, I63_MAX, I63_MAX),
            ]),
            action(5, node=N_X, hash=HASH_HELLO, size=I63_MAX),
        ]),
    ),
    (
        "unknown-key-in-action",
        "An unknown key (4) in a known add-edge action. Readers apply the "
        "action ignoring the key, and keep the operation as partially decoded.",
        op(DEV_A, 10, 1760000005001, 0, [
            action(1, source=N_X, label="b", sink=N_Y, extra={4: "future field"}),
        ]),
    ),
    (
        "unknown-key-in-operation",
        "An unknown key (6) in the operation map: partially decoded.",
        op(DEV_A, 11, 1760000005002, 0, [action(3, node=N_X)], extra={6: 0}),
    ),
    (
        "unknown-keys",
        "Unknown map keys of several types in the operation and in a known "
        "action: partially decoded, the action still applies.",
        op(DEV_A, 9, 1760000005000, 0, [
            action(1, source=N_X, label="b", sink=N_Y,
                   extra={4: "future field", 1000: [1, b"\x00", None]}),
        ], extra={6: {0: 1, 7: "nested"}, 24: b"\xff" * 3}),
    ),
    (
        "unknown-keys-other-types",
        "Values under unknown keys may have types that format version 1 does "
        "not use (booleans, negative integers, floats, undefined, tags, maps "
        "with text keys, uints of 2^63 and more): the operation is valid and "
        "partially decoded.",
        op(DEV_A, 13, 1760000005003, 0, [
            action(3, node=N_X, extra={5: True, 6: -1, 7: Float(1.5)}),
        ], extra={
            6: False, 7: -(2**64), 8: Float(100000.0), 9: Float(1.1),
            10: cbor2.undefined, 11: cbor2.CBORTag(1, 1760000000),
            12: {"text key": 1, 2: [None, True]}, 13: U64_MAX,
            14: cbor2.CBORSimpleValue(32),
        }),
    ),
    (
        "text-key-in-operation",
        "A map key that is not an unsigned integer in the operation and in an "
        "action is a key the reader does not know: partially decoded. (Keys "
        "of mixed types sort by the bytes of their encodings.)",
        op(DEV_A, 14, 1760000005004, 0, [
            action(3, node=N_X, extra={"note": "text key"}),
        ], extra={"later": 1, -1: 2}),
    ),
    (
        "unknown-kind",
        "An action kind that format version 1 does not define (99) between "
        "two known actions. The known actions apply (their tags keep indices "
        "0 and 2); the operation is partially decoded.",
        op(DEV_B, 2, 1760000006000, 0, [
            action(3, node=N_Q),
            action(99, extra={1: N_Q, 2: [1, 2, 3], 3: None}),
            action(1, source=N_Q, label="k", sink=N_Q),
        ]),
    ),
    (
        "unknown-kind-large",
        "An unknown action kind with an 8-byte kind number and no fields.",
        op(DEV_B, 3, 1760000006001, 0, [action(2**40)]),
    ),
]

# Operations with a format version this reader does not know. Readers read
# only device (key 1) and seq (key 2) and defer them.
UNKNOWN_VERSION = [
    (
        "format-version-2",
        "Format version 2 with fields version 1 does not define.",
        {0: 2, 1: DEV_A, 2: 10, 3: 1760000007000, 4: 0, 5: [], 9: "v2 only"},
        2, DEV_A, 10,
    ),
    (
        "format-version-2-other-types",
        "Format version 2 whose other keys have types and values that version "
        "1 would refuse: a reader still reads its device and seq.",
        {0: 2, 1: DEV_B, 2: 4, 3: -5, 4: Float(1.5), 5: True,
         6: cbor2.CBORTag(42, [b"x"]), 7: U64_MAX, "text": cbor2.undefined},
        2, DEV_B, 4,
    ),
    (
        "format-version-0",
        "Format version 0, which no version defines.",
        {0: 0, 1: DEV_A, 2: 1},
        0, DEV_A, 1,
    ),
]

# --- Invalid encodings ------------------------------------------------------
# Decoders must reject these (shown as raw hex because no correct encoder
# produces them).


def nested_arrays(depth, inner):
    return "81" * (depth - 1) + inner


INVALID_CBOR = [
    ("indefinite-array", "9f01ff", "Indefinite-length array."),
    ("indefinite-bytes", "5f4101ff", "Indefinite-length byte string."),
    ("indefinite-map", "bf0001ff", "Indefinite-length map."),
    ("non-shortest-uint", "1817", "23 encoded with a one-byte argument."),
    ("non-shortest-length", "780161", "Text of length 1 with a one-byte length."),
    ("non-shortest-uint64", "1b00000000ffffffff", "2^32-1 in eight bytes."),
    ("non-shortest-negative", "3800", "-1 encoded with a one-byte argument."),
    ("non-shortest-tag", "d80100", "Tag 1 encoded with a one-byte argument."),
    ("non-shortest-float32", "fa3f800000",
     "1.0 as a single-precision float; the half-precision f93c00 is shortest."),
    ("non-shortest-float64", "fb3ff8000000000000",
     "1.5 as a double; the half-precision f93e00 is shortest."),
    # NaNs: a shorter form exists when the mantissa bits that the shorter
    # width drops are all zero (docs/storage-sync.md, phase 1 of Decoding);
    # converting a signalling NaN in hardware would quiet it
    ("non-shortest-nan-quiet-float32", "fa7fc00000",
     "The quiet NaN as a single-precision float; f97e00 is shortest."),
    ("non-shortest-nan-signalling-float32", "fa7f802000",
     "A signalling NaN as a single-precision float whose dropped 13 bits are "
     "zero; the half-precision signalling NaN f97c01 is shortest."),
    ("non-shortest-nan-quiet-float64", "fb7ff8000000000000",
     "The quiet NaN as a double; fa7fc00000 (and f97e00) are shorter."),
    ("non-shortest-nan-signalling-float64", "fb7ff0000020000000",
     "A signalling NaN as a double whose dropped 29 bits are zero; the "
     "single-precision signalling NaN fa7f800001 is shortest."),
    ("non-shortest-nan-signalling-float64-negative", "fbfff0000020000000",
     "A negative signalling NaN as a double; faff800001 is shortest."),
    ("non-shortest-nan-signalling-float64-half", "fb7ff0040000000000",
     "A signalling NaN as a double whose payload fits a half-precision "
     "float; f97c01 is shortest."),
    ("two-byte-simple-below-32", "f814",
     "The simple value 20 (false) in two bytes, which is not well-formed."),
    ("unsorted-keys", "a2020001 00".replace(" ", ""), "Map keys 2 then 1."),
    ("duplicate-keys", "a201000101", "Map key 1 twice."),
    ("mixed-keys-length-first", "a26161021903e801",
     "Map keys \"a\" then 1000: sorted shortest encoding first (RFC 7049), "
     "not by the bytes of the encodings (1903e8 before 6161)."),
    ("break", "ff", "A break code outside an indefinite-length item."),
    ("trailing-bytes", "0000", "Two items where one is expected."),
    ("truncated", "8201", "Array of two items with one present."),
    ("truncated-argument", "19ff", "Two-byte argument with one byte."),
    ("reserved-info", "1c", "Additional information 28."),
    ("reserved-info-simple", "fc", "Additional information 28 in major type 7."),
    ("invalid-utf8", "62c328", "Text that is not UTF-8."),
    ("depth-17", nested_arrays(17, "80"),
     "Arrays nested 17 deep (the limit is 16)."),
    ("depth-17-tags", "c1" * 16 + "80",
     "Sixteen tags around an array: 17 levels."),
]

# Well-formed deterministic CBOR of types and shapes outside what version 1
# writes. Phase 1 of decoding accepts them (and re-encodes them to the same
# bytes); none is an operation.
WELL_FORMED_CBOR = [
    ("negative-int", "20", "Negative integer -1."),
    ("negative-int-min", "3bffffffffffffffff", "The negative integer -2^64."),
    ("float16", "f93c00", "Half-precision 1.0."),
    ("float32", "fa47c35000", "Single-precision 100000.0."),
    ("float64", "fb3ff199999999999a", "Double-precision 1.1."),
    ("nan-quiet-float16", "f97e00", "The half-precision quiet NaN."),
    ("nan-signalling-float16", "f97c01", "A half-precision signalling NaN."),
    ("nan-quiet-float32", "fa7fc00001",
     "A single-precision quiet NaN with a payload bit that half precision "
     "drops."),
    ("nan-signalling-float32", "fa7f800001",
     "A single-precision signalling NaN with a payload bit that half "
     "precision drops."),
    ("nan-quiet-float64", "fb7ff8000000000001",
     "A double quiet NaN with a payload bit that single precision drops."),
    ("nan-signalling-float64", "fb7ff0000000000001",
     "A double signalling NaN with a payload bit that single precision "
     "drops (converting it would quiet it, but it has no shorter form)."),
    ("nan-signalling-float64-high-drop", "fb7ff0000010000000",
     "A double signalling NaN whose highest dropped bit is set."),
    ("false", "f4", "The simple value false."),
    ("true", "f5", "The simple value true."),
    ("undefined", "f7", "The simple value undefined."),
    ("simple-32", "f820", "The simple value 32, in two bytes."),
    ("tag", "c11a514b67b0", "Tag 1 (epoch time)."),
    ("uint64-max", "1bffffffffffffffff", "2^64-1."),
    ("mixed-keys", "a21903e8026161" + "01",
     "Map keys 1000 then \"a\", sorted by the bytes of their encodings."),
    ("depth-16", nested_arrays(16, "8100"),
     "Arrays nested 16 deep, the limit (the integer inside adds no level)."),
]


def invalid_op(name, value, description, id=None):
    return (name, canonical(value).hex(), description, id)


def v1(seq=1, wall=0, counter=0, actions=None, **extra):
    m = {0: 1, 1: DEV_A, 2: seq, 3: wall, 4: counter, 5: actions or []}
    m.update(extra)
    return m


def with_action(a):
    return v1(actions=[a])


ID_A1 = (DEV_A, 1)

# Well-formed CBOR that is not a valid operation. When the permanent keys 1
# and 2 can be read, `id` gives them: such an operation is applied as an
# empty operation (its seq is consumed).
INVALID_OPERATIONS = [
    invalid_op("not-a-map", [1, DEV_A, 1], "An array, not a map."),
    invalid_op("missing-version", {1: DEV_A, 2: 1, 3: 0, 4: 0, 5: []},
               "No format version."),
    invalid_op("version-not-uint", {0: "1", 1: DEV_A, 2: 1, 3: 0, 4: 0, 5: []},
               "A format version that is text."),
    invalid_op("short-device", {0: 1, 1: DEV_A[:15], 2: 1, 3: 0, 4: 0, 5: []},
               "A 15-byte device."),
    invalid_op("seq-zero", v1(seq=0), "seq 0 (sequences start at 1)."),
    invalid_op("seq-2^63", v1(seq=2**63), "seq 2^63 (every uint is below 2^63)."),
    invalid_op("seq-2^63-other-version", {0: 2, 1: DEV_A, 2: 2**63},
               "seq 2^63 in an operation of an unknown version: the seq of "
               "every version is below 2^63."),
    invalid_op("counter-too-large", v1(counter=2**32),
               "An HLC counter above 2^32-1.", ID_A1),
    invalid_op("wall-2^63", v1(wall=2**63), "HLC wall 2^63.", ID_A1),
    invalid_op("wall-negative", v1(wall=-1), "A negative HLC wall.", ID_A1),
    invalid_op("missing-actions", {0: 1, 1: DEV_A, 2: 1, 3: 0, 4: 0},
               "No actions.", ID_A1),
    invalid_op("actions-not-array", v1(actions={0: 3, 1: N_A}),
               "Actions that are a map.", ID_A1),
    invalid_op("action-not-map", v1(actions=[[3, N_A]]),
               "An action that is an array.", ID_A1),
    invalid_op("kind-2^63", with_action({0: 2**63}),
               "An (unknown) action kind of 2^63.", ID_A1),
    invalid_op("edge-label-bytes", with_action({0: 1, 1: N_A, 2: b"b", 3: N_Z}),
               "An add-edge label that is a byte string.", ID_A1),
    invalid_op("label-nul", with_action({0: 1, 1: N_A, 2: "a\x00b", 3: N_Z}),
               "A label containing U+0000.", ID_A1),
    invalid_op("source-not-nid", with_action({0: 1, 1: "a", 2: "l", 3: N_Z}),
               "An add-edge source that is not a NID.", ID_A1),
    invalid_op("node-too-long", with_action({0: 3, 1: N_A + "x"}),
               "A node of 13 characters.", ID_A1),
    invalid_op("node-not-base62", with_action({0: 3, 1: "Ab3dEf6hIj9-"}),
               "A node of 12 characters, one of them not base62.", ID_A1),
    invalid_op("node-non-ascii", with_action({0: 3, 1: "Ab3dEf6hIj9é"}),
               "A node of 12 characters, one of them not ASCII.", ID_A1),
    invalid_op("short-hash", with_action({0: 5, 1: N_A, 2: HASH_HELLO[:31], 3: 5}),
               "A 31-byte blob hash.", ID_A1),
    invalid_op("missing-size", with_action({0: 5, 1: N_A, 2: HASH_HELLO}),
               "A blob hash without a size.", ID_A1),
    invalid_op("size-2^63", with_action({0: 5, 1: N_A, 2: HASH_HELLO, 3: 2**63}),
               "A size of 2^63.", ID_A1),
    invalid_op("size-with-null-hash", with_action({0: 5, 1: N_A, 2: None, 3: 0}),
               "A size given with a null hash.", ID_A1),
    invalid_op("bad-tag", with_action({0: 4, 1: N_A, 4: [[DEV_A, 1]]}),
               "A removed tag with two elements.", ID_A1),
    invalid_op("tag-seq-2^63",
               with_action({0: 4, 1: N_A, 4: [[DEV_A, 2**63, 0]]}),
               "A removed tag with seq 2^63.", ID_A1),
    invalid_op("tag-index-2^63",
               with_action({0: 4, 1: N_A, 4: [[DEV_A, 1, 2**63]]}),
               "A removed tag with index 2^63.", ID_A1),
    invalid_op("tags-unsorted",
               with_action({0: 4, 1: N_A, 4: [[DEV_B, 1, 0], [DEV_A, 1, 0]]}),
               "Removed tags not sorted by device.", ID_A1),
    invalid_op("tags-unsorted-index",
               with_action({0: 2, 1: N_A, 2: "", 3: N_Z,
                            4: [[DEV_A, 1, 2], [DEV_A, 1, 1]]}),
               "Removed tags of one operation not sorted by index.", ID_A1),
    invalid_op("tags-duplicate",
               with_action({0: 4, 1: N_A, 4: [[DEV_A, 1, 0], [DEV_A, 1, 0]]}),
               "A removed tag listed twice.", ID_A1),
    invalid_op("known-key-other-type-with-unknown-key",
               with_action({0: 3, 1: N_A, 9: "fine"}) | {3: Float(1.0)},
               "An unknown key does not excuse a known field of the wrong type "
               "(an HLC wall that is a float).", ID_A1),
]

# --- Segments -----------------------------------------------------------


def seg_key(device, start, end, content):
    h = blake3.blake3(content).digest()[:16].hex()
    return f"ops/v1/{device.hex()}/{end:020d}-{start:020d}-{h}.seg"


def segment(name, description, device, start, end, op_bytes):
    value = [1, GRAPH, device, start, end, op_bytes]
    content = canonical(value)
    return {
        "name": name,
        "description": description,
        "segment": {
            "version": 1,
            "graph": GRAPH.hex(),
            "device": device.hex(),
            "seqStart": start,
            "seqEnd": end,
            "operations": [b.hex() for b in op_bytes],
        },
        "cbor": content.hex(),
        "contentHash": blake3.blake3(content).hexdigest(),
        "key": seg_key(device, start, end, content),
    }


def invalid_segment(name, description, value, key_device, key_start, key_end,
                    key_content=None):
    content = canonical(value)
    return {
        "name": name,
        "description": description,
        "cbor": content.hex(),
        "key": seg_key(key_device, key_start, key_end,
                       content if key_content is None else key_content),
    }


def op_bytes(device, seq):
    return canonical(operation_value(op(device, seq, 1760000000000 + seq, 0,
                                        [action(3, node=f"node{seq:08d}")])))


INVALID_SEGMENTS = [
    invalid_segment(
        "count-mismatch", "Seq 1-3 holding two operations.",
        [1, GRAPH, DEV_A, 1, 3, [op_bytes(DEV_A, 1), op_bytes(DEV_A, 2)]],
        DEV_A, 1, 3),
    invalid_segment(
        "seq-mismatch", "Seq 1-2 holding operations 1 and 3.",
        [1, GRAPH, DEV_A, 1, 2, [op_bytes(DEV_A, 1), op_bytes(DEV_A, 3)]],
        DEV_A, 1, 2),
    invalid_segment(
        "device-mismatch", "A segment of device A holding device B's operation.",
        [1, GRAPH, DEV_A, 1, 1, [op_bytes(DEV_B, 1)]],
        DEV_A, 1, 1),
    invalid_segment(
        "unreadable-operation",
        "An operation whose device and seq cannot be read (not a map).",
        [1, GRAPH, DEV_A, 1, 1, [canonical([1, DEV_A, 1])]],
        DEV_A, 1, 1),
    invalid_segment(
        "key-range-mismatch", "Content for seq 1-1 under a key for seq 1-2.",
        [1, GRAPH, DEV_A, 1, 1, [op_bytes(DEV_A, 1)]],
        DEV_A, 1, 2),
    invalid_segment(
        "key-device-mismatch", "Device A's segment under device B's prefix.",
        [1, GRAPH, DEV_A, 1, 1, [op_bytes(DEV_A, 1)]],
        DEV_B, 1, 1),
    invalid_segment(
        "content-hash-mismatch", "A key whose content hash is of other bytes.",
        [1, GRAPH, DEV_A, 1, 1, [op_bytes(DEV_A, 1)]],
        DEV_A, 1, 1, key_content=b"other"),
    invalid_segment(
        "wrong-graph", "A segment of another graph.",
        [1, bytes(16), DEV_A, 1, 1, [op_bytes(DEV_A, 1)]],
        DEV_A, 1, 1),
    invalid_segment(
        "empty", "No operations (seq 1-0).",
        [1, GRAPH, DEV_A, 1, 0, []],
        DEV_A, 1, 0),
    invalid_segment(
        "seq-end-2^63", "seq end 2^63.",
        [1, GRAPH, DEV_A, 2**63, 2**63, [op_bytes(DEV_A, 1)]],
        DEV_A, 2**63, 2**63),
]


# --- HLC ------------------------------------------------------------------


def successor(w, c):
    return (w + 1, 0) if c == U32_MAX else (w, c + 1)


def local_event(state, now):
    w, c = state
    return (now, 0) if now > w else successor(w, c)


def receive(state, remote, now):
    if remote[0] > now + MAX_DRIFT:
        return "defer"
    return max((now, 0), successor(*state), successor(*remote))


HLC_CASES = [
    ("local-clock-ahead", "local", (100, 5), None, 200),
    ("local-clock-behind", "local", (300, 5), None, 200),
    ("local-equal", "local", (200, 5), None, 200),
    ("local-counter-overflow", "local", (300, U32_MAX), None, 200),
    ("receive-now-largest", "receive", (100, 1), (150, 9), 1000),
    ("receive-local-largest", "receive", (2000, 1), (1500, 9), 1000),
    ("receive-remote-largest", "receive", (100, 1), (1500, 9), 1000),
    ("receive-same-wall", "receive", (1500, 4), (1500, 9), 1000),
    ("receive-remote-overflow", "receive", (100, 1), (1500, U32_MAX), 1000),
    ("receive-at-drift-limit", "receive", (0, 0), (1000 + MAX_DRIFT, 0), 1000),
    ("receive-beyond-drift", "receive", (0, 0), (1001 + MAX_DRIFT, 0), 1000),
]


def hlc_json(name, event, state, remote, now):
    if event == "local":
        result = local_event(state, now)
    else:
        result = receive(state, remote, now)
    out = {"name": name, "event": event, "state": list(state), "now": now}
    if remote is not None:
        out["remote"] = list(remote)
    out["result"] = result if result == "defer" else list(result)
    return out


def main():
    operations = []
    by_name = {}
    for name, description, o in OPERATIONS:
        encoded = canonical(operation_value(o))
        if name not in ("text-key-in-operation", "unknown-keys-other-types"):
            # Without keys of mixed types, cbor2 alone gives the same bytes.
            assert encoded == cbor2.dumps(operation_value(o), canonical=True), name
        by_name[name] = encoded
        operations.append({
            "name": name,
            "description": description,
            "operation": operation_json(o),
            "fullyDecoded": not o["extra"] and all(
                a["kind"] in (1, 2, 3, 4, 5) and not a["extra"] for a in o["actions"]),
            "cbor": encoded.hex(),
        })

    unknown_version = [
        {
            "name": name,
            "description": description,
            "version": version,
            "device": device.hex(),
            "seq": seq,
            "cbor": canonical(value).hex(),
        }
        for name, description, value, version, device, seq in UNKNOWN_VERSION
    ]

    a_ops = [op_bytes(DEV_A, s) for s in (1, 2, 3)]
    segments = [
        segment("three-ops", "Operations 1-3 of one device.", DEV_A, 1, 3, a_ops),
        segment("single-op", "One operation (seq 2) of device B.", DEV_B, 2, 2,
                [by_name["unknown-kind"]]),
        segment("large-seqs", "A segment whose sequence numbers need all 20 "
                "digits of the key (seq 2^63-1, the largest).", DEV_B, I63_MAX,
                I63_MAX, [by_name["boundary-uints"]]),
    ]

    # BLAKE3 hashes 1024-byte chunks and joins them in a binary tree:
    # contents of one chunk, of exactly 2^n chunks, one byte more, and odd
    # numbers of chunks reach its several paths (and, in implementations
    # that hash several chunks at once, their SIMD code)
    blobs = []
    multi_chunk = [bytes(i % 251 for i in range(n)) for n in (
        1023, 1024, 1025, 2048, 2049, 3072, 4096, 4097, 5121, 7168, 8193,
        102400)]
    for content in (b"", b"hello", bytes(range(251)) * 5, *multi_chunk):
        h = blake3.blake3(content).hexdigest()
        blobs.append({
            "name": f"{len(content)}-bytes",
            "content": content.hex(),
            "hash": h,
            "path": f"blobs/{h[:2]}/{h}",
            "key": f"blobs/v1/{h}",
        })

    vectors = {
        "_comment": "Shared test vectors for docs/storage-sync.md; see README.md. "
                    "Generated by generate.py; do not edit by hand.",
        "maxDrift": MAX_DRIFT,
        "operations": operations,
        "unknownVersionOperations": unknown_version,
        "wellFormedCBOR": [{"name": n, "cbor": h, "description": d}
                           for n, h, d in WELL_FORMED_CBOR],
        "invalidCBOR": [{"name": n, "cbor": h, "description": d}
                        for n, h, d in INVALID_CBOR],
        "invalidOperations": [
            {"name": n, "cbor": h, "description": d,
             "id": None if i is None else {"device": i[0].hex(), "seq": i[1]}}
            for n, h, d, i in INVALID_OPERATIONS],
        "segments": segments,
        "invalidSegments": INVALID_SEGMENTS,
        "blobs": blobs,
        "hlc": [hlc_json(*c) for c in HLC_CASES],
    }
    json.dump(vectors, sys.stdout, indent=2, ensure_ascii=False)
    sys.stdout.write("\n")


if __name__ == "__main__":
    main()
