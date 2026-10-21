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


def canonical(value):
    return cbor2.dumps(value, canonical=True)


# --- CBOR values in JSON -------------------------------------------------
# {"uint": n} | {"bytes": hex} | {"text": s} | {"array": [...]}
# | {"map": [[key, value], ...]} | null


def cbor_json(value):
    if value is None:
        return None
    if isinstance(value, bool):
        raise TypeError("booleans are outside the subset")
    if isinstance(value, int):
        assert 0 <= value <= U64_MAX
        return {"uint": value}
    if isinstance(value, bytes):
        return {"bytes": value.hex()}
    if isinstance(value, str):
        return {"text": value}
    if isinstance(value, list):
        return {"array": [cbor_json(v) for v in value]}
    if isinstance(value, dict):
        return {"map": [[k, cbor_json(v)] for k, v in sorted(value.items())]}
    raise TypeError(value)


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
        out["extra"] = [[k, cbor_json(v)] for k, v in sorted(a["extra"].items())]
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
        out["extra"] = [[k, cbor_json(v)] for k, v in sorted(op["extra"].items())]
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


OPERATIONS = [
    (
        "add-edge",
        "A single add-edge action.",
        op(DEV_A, 1, 1760000000000, 0, [
            action(1, source="000000000000", label="tags", sink="pbYxBO6fzBQV"),
        ]),
    ),
    (
        "add-node",
        "A single add-node action.",
        op(DEV_A, 2, 1760000000001, 0, [action(3, node="Ab3dEf6hIj9L")]),
    ),
    (
        "remove-edge",
        "Remove-edge listing two observed tags from two devices.",
        op(DEV_B, 7, 1760000000500, 3, [
            action(2, source="000000000000", label="tags", sink="pbYxBO6fzBQV",
                   removed=[(DEV_A, 1, 0), (DEV_B, 3, 2)]),
        ]),
    ),
    (
        "remove-edge-no-tags",
        "Remove-edge with an empty removed-tags array.",
        op(DEV_B, 8, 1760000000500, 4, [
            action(2, source="a", label="", sink="b", removed=[]),
        ]),
    ),
    (
        "delete-node",
        "Deleting a node: remove incident edges, its node tag, and its data.",
        op(DEV_A, 3, 1760000001000, 0, [
            action(2, source="Ab3dEf6hIj9L", label="next", sink="Zz9yXx8wVv7U",
                   removed=[(DEV_A, 2, 1)]),
            action(2, source="000000000000", label="", sink="Ab3dEf6hIj9L",
                   removed=[(DEV_B, 5, 0), (DEV_A, 1, 4)]),
            action(4, node="Ab3dEf6hIj9L", removed=[(DEV_A, 2, 0)]),
            action(5, node="Ab3dEf6hIj9L", hash=None),
        ]),
    ),
    (
        "set-data",
        "Set data to the BLAKE3 hash of the 5 bytes \"hello\".",
        op(DEV_A, 4, 1760000002000, 0, [
            action(5, node="Ab3dEf6hIj9L", hash=HASH_HELLO, size=5),
        ]),
    ),
    (
        "set-data-null",
        "Remove a node's data: hash null, size absent.",
        op(DEV_A, 5, 1760000002000, 1, [action(5, node="Ab3dEf6hIj9L", hash=None)]),
    ),
    (
        "every-kind",
        "One action of every kind in a single operation.",
        op(DEV_B, 1, 1760000003000, 0, [
            action(3, node="Qq1wEe2rTt3Y"),
            action(1, source="Qq1wEe2rTt3Y", label="name", sink="Uu4iOo5pAa6S"),
            action(5, node="Uu4iOo5pAa6S", hash=HASH_HELLO, size=5),
            action(2, source="x", label="y", sink="z", removed=[(DEV_A, 9, 0)]),
            action(4, node="x", removed=[(DEV_A, 9, 1)]),
        ]),
    ),
    (
        "empty-actions",
        "An operation with no actions (valid, though writers never produce it).",
        op(DEV_A, 6, 0, 0, []),
    ),
    (
        "unicode-text",
        "Labels and node names are arbitrary UTF-8 text.",
        op(DEV_A, 7, 1760000004000, 0, [
            action(1, source="Ab3dEf6hIj9L", label="café → \U0001f600",
                   sink="Zz9yXx8wVv7U"),
        ]),
    ),
    (
        "long-label",
        "A text string of 300 bytes (two-byte length argument).",
        op(DEV_A, 8, 1760000004001, 0, [
            action(1, source="Ab3dEf6hIj9L", label="l" * 300, sink="Zz9yXx8wVv7U"),
        ]),
    ),
    (
        "large-uints",
        "Maximum values: wall 2^64-1, counter 2^32-1, seq 2^64-1, tag fields "
        "at each argument width, size 2^32.",
        op(DEV_B, U64_MAX, U64_MAX, U32_MAX, [
            action(2, source="a", label="b", sink="c", removed=[
                (DEV_A, 23, 24), (DEV_A, 255, 256), (DEV_A, 65535, 65536),
                (DEV_A, U32_MAX, 2**32), (DEV_A, U64_MAX, U64_MAX),
            ]),
            action(5, node="a", hash=HASH_HELLO, size=2**32),
        ]),
    ),
    (
        "unknown-key-in-action",
        "An unknown key (4) in a known add-edge action. Readers apply the "
        "action ignoring the key, and keep the operation as partially decoded.",
        op(DEV_A, 10, 1760000005001, 0, [
            action(1, source="a", label="b", sink="c", extra={4: "future field"}),
        ]),
    ),
    (
        "unknown-key-in-operation",
        "An unknown key (6) in the operation map: partially decoded.",
        op(DEV_A, 11, 1760000005002, 0, [action(3, node="a")], extra={6: 0}),
    ),
    (
        "unknown-keys",
        "Unknown map keys of several types in the operation and in a known "
        "action: partially decoded, the action still applies.",
        op(DEV_A, 9, 1760000005000, 0, [
            action(1, source="a", label="b", sink="c",
                   extra={4: "future field", 1000: [1, b"\x00", None]}),
        ], extra={6: {0: 1, 7: "nested"}, 24: b"\xff" * 3}),
    ),
    (
        "unknown-kind",
        "An action kind that format version 1 does not define (99) between "
        "two known actions. The known actions apply (their tags keep indices "
        "0 and 2); the operation is partially decoded.",
        op(DEV_B, 2, 1760000006000, 0, [
            action(3, node="Qq1wEe2rTt3Y"),
            action(99, extra={1: "Qq1wEe2rTt3Y", 2: [1, 2, 3], 3: None}),
            action(1, source="Qq1wEe2rTt3Y", label="k", sink="Qq1wEe2rTt3Y"),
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
]

# --- Invalid encodings ------------------------------------------------------
# Decoders must reject these (shown as raw hex because no correct encoder
# produces them).

INVALID_CBOR = [
    ("indefinite-array", "9f01ff", "Indefinite-length array."),
    ("indefinite-bytes", "5f4101ff", "Indefinite-length byte string."),
    ("non-shortest-uint", "1817", "23 encoded with a one-byte argument."),
    ("non-shortest-length", "780161", "Text of length 1 with a one-byte length."),
    ("non-shortest-uint64", "1b00000000ffffffff", "2^32-1 in eight bytes."),
    ("unsorted-keys", "a2020001 00".replace(" ", ""), "Map keys 2 then 1."),
    ("duplicate-keys", "a201000101", "Map key 1 twice."),
    ("text-key", "a1616100", "A text map key."),
    ("negative-int", "20", "Negative integer -1."),
    ("float", "f93c00", "Half-precision float 1.0."),
    ("true", "f5", "The simple value true."),
    ("undefined", "f7", "The simple value undefined."),
    ("tag", "c11a514b67b0", "Tag 1 (epoch time)."),
    ("trailing-bytes", "0000", "Two items where one is expected."),
    ("truncated", "8201", "Array of two items with one present."),
    ("truncated-argument", "19ff", "Two-byte argument with one byte."),
    ("reserved-info", "1c", "Additional information 28."),
    ("invalid-utf8", "62c328", "Text that is not UTF-8."),
]

# Well-formed CBOR that is not a valid operation.
INVALID_OPERATIONS = [
    ("not-a-map", canonical([1, DEV_A, 1]).hex(), "An array, not a map."),
    ("missing-version", canonical({1: DEV_A, 2: 1, 3: 0, 4: 0, 5: []}).hex(),
     "No format version."),
    ("short-device", canonical({0: 1, 1: DEV_A[:15], 2: 1, 3: 0, 4: 0, 5: []}).hex(),
     "A 15-byte device."),
    ("seq-zero", canonical({0: 1, 1: DEV_A, 2: 0, 3: 0, 4: 0, 5: []}).hex(),
     "seq 0 (sequences start at 1)."),
    ("counter-too-large",
     canonical({0: 1, 1: DEV_A, 2: 1, 3: 0, 4: 2**32, 5: []}).hex(),
     "An HLC counter above 2^32-1."),
    ("missing-actions", canonical({0: 1, 1: DEV_A, 2: 1, 3: 0, 4: 0}).hex(),
     "No actions."),
    ("edge-label-bytes",
     canonical({0: 1, 1: DEV_A, 2: 1, 3: 0, 4: 0,
                5: [{0: 1, 1: "a", 2: b"b", 3: "c"}]}).hex(),
     "An add-edge label that is a byte string."),
    ("short-hash",
     canonical({0: 1, 1: DEV_A, 2: 1, 3: 0, 4: 0,
                5: [{0: 5, 1: "a", 2: HASH_HELLO[:31], 3: 5}]}).hex(),
     "A 31-byte blob hash."),
    ("missing-size",
     canonical({0: 1, 1: DEV_A, 2: 1, 3: 0, 4: 0,
                5: [{0: 5, 1: "a", 2: HASH_HELLO}]}).hex(),
     "A blob hash without a size."),
    ("size-with-null-hash",
     canonical({0: 1, 1: DEV_A, 2: 1, 3: 0, 4: 0,
                5: [{0: 5, 1: "a", 2: None, 3: 0}]}).hex(),
     "A size given with a null hash."),
    ("bad-tag",
     canonical({0: 1, 1: DEV_A, 2: 1, 3: 0, 4: 0,
                5: [{0: 4, 1: "a", 4: [[DEV_A, 1]]}]}).hex(),
     "A removed tag with two elements."),
]

# --- Segments -----------------------------------------------------------


def seg_key(device, start, end, content):
    h = blake3.blake3(content).digest()[:16].hex()
    return f"ops/v1/{device.hex()}/{start:020d}-{end:020d}-{h}.seg"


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

    a_ops = [canonical(operation_value(op(DEV_A, s, 1760000000000 + s, 0,
                                          [action(3, node=f"node{s:08d}")])))
             for s in (1, 2, 3)]
    segments = [
        segment("three-ops", "Operations 1-3 of one device.", DEV_A, 1, 3, a_ops),
        segment("single-op", "One operation (seq 2) of device B.", DEV_B, 2, 2,
                [by_name["unknown-kind"]]),
        segment("large-seqs", "A segment whose sequence numbers need all 20 "
                "digits of the key.", DEV_B, U64_MAX, U64_MAX,
                [by_name["large-uints"]]),
    ]

    blobs = []
    for content in (b"", b"hello", bytes(range(251)) * 5):
        h = blake3.blake3(content).hexdigest()
        blobs.append({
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
        "invalidCBOR": [{"name": n, "cbor": h, "description": d}
                        for n, h, d in INVALID_CBOR],
        "invalidOperations": [{"name": n, "cbor": h, "description": d}
                              for n, h, d in INVALID_OPERATIONS],
        "segments": segments,
        "blobs": blobs,
        "hlc": [hlc_json(*c) for c in HLC_CASES],
    }
    json.dump(vectors, sys.stdout, indent=2, ensure_ascii=False)
    sys.stdout.write("\n")


if __name__ == "__main__":
    main()
