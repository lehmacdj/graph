#!/usr/bin/env python3
"""Test vectors for the ids of changes: ./generate-change-ids.py

A change is a CBOR map in deterministic encoding. In every version, key 0 is
the format version (an unsigned integer below 2^63), key 5 the array of
actions, and key 7 holds 8 random bytes. Then

  A   = SHA-256 of the encoded actions, one after another. In an action that
        is a map with kind 5 (key 0) and bytes under key 4, those bytes are
        replaced by their SHA-256, in every version.
  id  = the first 16 bytes of the SHA-256 of the map, encoded with the byte
        string A under key 5.

So a program hashes each action as it writes it, and the small rest at the
end. Bytes that aren't such a map have no id. A segment holds each change as a
byte string, so a reader skips only the ones without an id. Two different
changes never hash the same bytes: key 5 of a change is never a byte string,
items end by themselves, and content is always replaced.
"""
import hashlib
import json
import struct

sha = lambda data: hashlib.sha256(data).digest()


def head(major, n):
    if n < 24:
        return bytes([major << 5 | n])
    for info, code in (24, ">B"), (25, ">H"), (26, ">I"), (27, ">Q"):
        if n < 1 << 8 * struct.calcsize(code):
            return bytes([major << 5 | info]) + struct.pack(code, n)


def encode(v):
    if v is None:
        return b"\xf6"
    if v is True:
        return b"\xf5"
    if isinstance(v, int):
        return head(0, v) if v >= 0 else head(1, -1 - v)
    if isinstance(v, bytes):
        return head(2, len(v)) + v
    if isinstance(v, str):
        return head(3, len(v.encode())) + v.encode()
    if isinstance(v, list):
        return head(4, len(v)) + b"".join(map(encode, v))
    items = sorted((encode(k), encode(x)) for k, x in v.items())
    return head(5, len(v)) + b"".join(k + x for k, x in items)


def hashed(a):
    if isinstance(a, dict) and a.get(0) == 5 and isinstance(a.get(4), bytes):
        return {**a, 4: sha(a[4])}
    return a


def vector(name, change):
    actions = sha(b"".join(encode(hashed(a)) for a in change[5]))
    rest = encode({**change, 5: actions})
    return {"name": name, "change": encode(change).hex(),
            "actionsHash": actions.hex(), "hashedMap": rest.hex(),
            "id": sha(rest)[:16].hex()}


DEVICE, BEFORE = bytes(range(16)), bytes(range(16, 32))
ANOTHER = bytes(range(8, 24))
RANDOM = bytes(range(32, 40))
EDGE = {0: 1, 1: "aaaaaaaaaaaa", 2: "bbbbbbbbbbbb", 3: "cccccccccccc"}


def change(*actions, **more):
    c = {0: 1, 1: DEVICE, 2: BEFORE, 3: 1_800_000_000_000, 4: 0,
         5: list(actions), 7: RANDOM, 8: "ge 1.4.2", 9: 540}
    return {**c, **{int(k[1:]): v for k, v in more.items()}}


def data(content, **more):
    a = {0: 5, 1: "aaaaaaaaaaaa", 2: sha(content), 3: len(content),
         4: content, 5: []}
    return {**a, **{int(k[1:]): v for k, v in more.items()}}


def main():
    first = change(EDGE)
    del first[2]
    before = change(EDGE)
    del before[8], before[9]
    without = data(b"text")
    del without[4]
    vectors = [
        vector("no-actions", change()),
        vector("add-edge", change(EDGE)),
        vector("the-first-change-of-a-database", first),
        vector("another-counter", change(EDGE, k4=1)),
        vector("the-same-edit-with-other-random-bytes",
               change(EDGE, k7=bytes(8))),
        vector("an-import", change(EDGE, k6=True)),
        vector("another-program", change(EDGE, k8="nodal")),
        vector("another-zone", change(EDGE, k9=-300)),
        vector("a-program-in-composed-letters",
               change(EDGE, k8="caf" + chr(0xe9))),
        vector("the-same-program-in-decomposed-letters",
               change(EDGE, k8="cafe" + chr(0x301))),
        vector("without-a-program-and-a-zone", before),
        vector("removal-of-tags", change(
            {**EDGE, 0: 2, 4: [[ANOTHER, 300], [BEFORE, 0], [BEFORE, 24]]})),
        vector("removal-of-a-tag-of-the-same-change", change(
            EDGE, {**EDGE, 0: 2, 4: [0, [BEFORE, 0]]})),
        vector("inline-content", change(data(b"text"))),
        vector("empty-inline-content", change(data(b""))),
        vector("the-same-content-in-a-blob", change(without)),
        vector("content-that-is-a-hash", change(data(sha(b"text")))),
        vector("invalid-content-that-differs-from-its-hash", change(
            data(b"text", k4=b"other"))),
        vector("deletion", change({0: 5, 1: "aaaaaaaaaaaa", 2: None, 5: []})),
        vector("two-actions", change(EDGE, data(b"text"))),
        vector("two-actions-in-the-other-order", change(data(b"text"), EDGE)),
        vector("300-actions", change(*[EDGE] * 300)),
        vector("unknown-kind-with-bytes-under-key-4", change(
            {0: 99, 4: b"text"})),
        vector("unknown-key-in-the-map", change(EDGE, k10="later")),
        vector("unknown-version", {**change(data(b"text")), 0: 2}),
        vector("unknown-version-with-actions-of-other-types",
               {0: 2, 5: [1, "a", [2], b"text"], 7: RANDOM}),
    ]
    assert len({v["id"] for v in vectors}) == len(vectors)
    no_id = [(n, encode(c)) for n, c in (
        ("actions-missing", {k: v for k, v in change().items() if k != 5}),
        ("actions-are-bytes", {**change(), 5: sha(b"")}),
        ("version-missing", {5: [], 7: RANDOM}),
        ("version-is-text", {**change(), 0: "1"}),
        ("random-bytes-missing", {0: 2, 5: []}),
        ("seven-random-bytes", change(k7=bytes(7))),
        ("not-a-map", [1, []]))]
    no_id += [("nothing", b""), ("a-map-that-ends-early", encode(change())[:-1]),
              ("a-byte-after-the-end", encode(change()) + b"\0")]
    # The last item of a segment: its changes, of which two have an id.
    items = encode([bytes.fromhex(vectors[1]["change"]), no_id[-2][1],
                    no_id[0][1], bytes.fromhex(vectors[2]["change"])])
    print(json.dumps({
        "changeIds": vectors,
        "noId": [{"name": n, "change": c.hex()} for n, c in no_id],
        "changesOfASegment": {
            "items": items.hex(),
            "ids": [vectors[1]["id"], None, None, vectors[2]["id"]]},
    }, indent=2))


if __name__ == "__main__":
    main()
