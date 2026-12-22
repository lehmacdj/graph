#!/usr/bin/env -S uv run --script
# /// script
# requires-python = ">=3.11"
# dependencies = ["cbor2==6.1.5", "cryptography==50.0.2"]
# ///
"""Generate encryption.json, the test vectors of
docs/storage-sync-next/encryption.md.

Independent of the Swift and Haskell implementations, which must reproduce
the bytes. Run: ./generate-encryption.py > encryption.json
"""

import hashlib
import json
import sys

import cbor2
from cryptography.hazmat.primitives import hashes, hmac
from cryptography.hazmat.primitives.ciphers.aead import ChaCha20Poly1305
from cryptography.hazmat.primitives.kdf.hkdf import HKDF

SEGMENT, BLOB, STATUS, DIRECTORY, SNAPSHOT = 1, 2, 5, 6, 7
CHUNK = 65_536
SEALED_CHUNK = CHUNK + 16
HEADER = 53
# Longer envelopes are given by their length and SHA-256 only.
MAX_HEX = 4_096

DEV_A = bytes.fromhex("00112233445566778899aabbccddeeff")
DEV_B = bytes.fromhex("f0e1d2c3b4a5968778695a4b3c2d1e0f")
ORIGIN = "000000000000"
NODE = "Ab3dEf6hIj9L"
LABEL = "Zz9yXx8wVv7U"


def sha256(data):
    return hashlib.sha256(data).digest()


def hkdf(ikm, salt, info, n):
    return HKDF(hashes.SHA256(), n, salt, info.encode("ascii")).derive(ikm)


def hmac256(key, data):
    h = hmac.HMAC(key, hashes.SHA256())
    h.update(data)
    return h.finalize()


def cbor(value):
    return cbor2.dumps(value, canonical=True)


class Graph:
    def __init__(self, graph_id, key):
        info = "io.github.lehmacdj.graph v1 "
        self.id = graph_id
        self.key = key
        self.key_id = hkdf(key, graph_id, info + "key id", 16)
        self.encryption_key = hkdf(key, graph_id, info + "object encryption", 32)
        self.name_key = hkdf(key, graph_id, info + "object names", 32)

    def json(self):
        return {
            "id": self.id.hex(),
            "key": self.key.hex(),
            "keyId": self.key_id.hex(),
            "encryptionKey": self.encryption_key.hex(),
            "nameKey": self.name_key.hex(),
        }

    def tag(self, domain, data):
        return hmac256(self.name_key, bytes([domain]) + data)


GRAPH = Graph(bytes.fromhex("6772617068206964206578616d706c65"), bytes(range(32)))
OTHER_KEY = Graph(GRAPH.id, bytes(range(32, 64)))
OTHER_GRAPH = Graph(bytes.fromhex("616e6f74686572206772617068206964"), GRAPH.key)


# --- Envelopes ---------------------------------------------------------------


def padme(n):
    e = n.bit_length() - 1
    s = e.bit_length()  # floor(log2 e) + 1
    unit = 1 << (e - s)
    return (n + unit - 1) // unit * unit


def frame(content, length=None, padded=None, fill=0):
    """The framed plaintext. The options break the format's rules."""
    length = len(content) if length is None else length
    padded = padme(len(content) + 8) if padded is None else padded
    framed = length.to_bytes(8, "big") + content
    return framed + bytes([fill]) * (padded - len(framed))


def seal_chunks(graph, kind, salt, chunks, version=1):
    header = b"gso" + bytes([version, kind]) + graph.key_id + salt
    assert len(header) == HEADER
    cipher = ChaCha20Poly1305(hmac256(graph.encryption_key, bytes([kind]) + salt))
    out = header
    for i, chunk in enumerate(chunks):
        last = i == len(chunks) - 1
        out += cipher.encrypt(i.to_bytes(11, "big") + bytes([last]), chunk, header)
    return out


def seal_framed(graph, kind, salt, framed, version=1):
    chunks = [framed[i : i + CHUNK] for i in range(0, len(framed), CHUNK)]
    return seal_chunks(graph, kind, salt, chunks, version)


def seal(graph, kind, salt, content, version=1):
    return seal_framed(graph, kind, salt, frame(content), version)


def salt(name):
    return sha256(b"salt of " + name.encode())


# --- Object names, relative to <prefix>/<graph id hex>/ -----------------------


def blob_name(content, graph=GRAPH):
    return "blobs/v1/" + graph.tag(BLOB, sha256(content)).hex()


def segment_name(content, device, start, end, graph=GRAPH):
    tag = graph.tag(SEGMENT, content)[:16].hex()
    return f"ops/v1/{device.hex()}/{end:020}-{start:020}-{tag}.seg"


def status_name(device):
    return "devices/v1/" + device.hex()


# --- Contents ----------------------------------------------------------------


def add_node(device, seq):
    return cbor({0: 1, 1: device, 2: seq, 3: 1760000000000 + seq, 4: 0,
                 5: [{0: 3, 1: NODE}]})


def add_edge(device, seq):
    return cbor({0: 1, 1: device, 2: seq, 3: 1760000000000 + seq, 4: 0,
                 5: [{0: 1, 1: ORIGIN, 2: LABEL, 3: NODE}]})


def segment(device, start, operations, graph=GRAPH):
    end = start + len(operations) - 1
    return cbor([1, graph.id, device, start, end, operations])


def status(device, head, vector, retired=None):
    return cbor([1, GRAPH.id, device, head, vector, "Test device", "vectors 1", retired])


def directory(devices, *later, graph=GRAPH):
    return cbor([1, graph.id, sorted(devices), *later])


def snapshot(vector, timestamp, devices, rows, graph=GRAPH):
    return cbor([1, graph.id, vector, timestamp, devices, rows])


def snapshot_name(content, total, graph=GRAPH):
    tag = graph.tag(SNAPSHOT, content)[:16].hex()
    return f"snapshots/v1/{total:020}-{tag}.snap"


def pattern(length):
    return bytes(i % 251 for i in range(length))


SEGMENT_ONE = segment(DEV_A, 1, [add_node(DEV_A, 1)])
SEGMENT_TWO = segment(DEV_B, 7, [add_node(DEV_B, 7), add_edge(DEV_B, 8)])
STATUS_A = status(DEV_A, 2, [[DEV_A, 2], [DEV_B, 8]])
STATUS_RETIRED = status(DEV_B, 8, [[DEV_B, 8]], [1760000005000, DEV_A])

DIRECTORY_NAME = "devices/v1/directory"
DIRECTORY_ONE = directory([DEV_A])
DIRECTORY_LATER = directory([DEV_B, DEV_A], {"later": 1})

# The state after add_node(DEV_A, 1).
SNAPSHOT_A = snapshot(
    [[DEV_A, 1]], [1760000000001, 0], [DEV_A],
    [[1, 0, 1, 0, NODE],
     [4, NODE, [1760000000001, 0], [1760000000001, 0]]])

# The largest content whose framed plaintext is exactly one chunk.
FULL_CHUNK = pattern(CHUNK - 8)
SEVERAL = pattern(300 * 1024)

# blob-one-chunk and blob-several-chunks share a salt, so that a chunk of one
# can be put into the other. A real writer never repeats a salt.
SHARED_SALT = salt("shared")

ENVELOPES = [
    # name, note, kind, salt, content, object name
    ("segment-one-operation", "A segment of one operation.",
     SEGMENT, None, SEGMENT_ONE, segment_name(SEGMENT_ONE, DEV_A, 1, 1)),
    ("segment-two-operations", "A segment of operations 7 and 8.",
     SEGMENT, None, SEGMENT_TWO, segment_name(SEGMENT_TWO, DEV_B, 7, 8)),
    ("blob-empty", "A blob of 0 bytes.", BLOB, None, b"", blob_name(b"")),
    ("blob-one-byte", "A blob of 1 byte, padded by 1.",
     BLOB, None, b"a", blob_name(b"a")),
    ("blob-one-chunk", "The framed plaintext is exactly one chunk.",
     BLOB, SHARED_SALT, FULL_CHUNK, blob_name(FULL_CHUNK)),
    ("blob-one-chunk-and-a-byte", "One byte more, which needs a second chunk.",
     BLOB, None, pattern(CHUNK - 7), blob_name(pattern(CHUNK - 7))),
    ("blob-several-chunks", "300 KiB in five chunks, the last one partial.",
     BLOB, SHARED_SALT, SEVERAL, blob_name(SEVERAL)),
    ("status", "The status of a live device.",
     STATUS, None, STATUS_A, status_name(DEV_A)),
    ("status-retired", "The status of a retired device.",
     STATUS, None, STATUS_RETIRED, status_name(DEV_B)),
    ("directory-one-device", "The directory as its creator writes it.",
     DIRECTORY, None, DIRECTORY_ONE, DIRECTORY_NAME),
    ("directory-later-element", "Two devices and an element that version 1 "
     "doesn't know. A reader ignores it, and a rewrite keeps it.",
     DIRECTORY, None, DIRECTORY_LATER, DIRECTORY_NAME),
    ("status-newer-version", "A status of format version 2 in another layout. "
     "It opens, and the reader reports that an upgrade is needed.",
     STATUS, None, cbor([2, "another layout"]), status_name(DEV_A)),
    ("directory-newer-version", "The same for the directory.",
     DIRECTORY, None, cbor([2, "another layout"]), DIRECTORY_NAME),
    ("snapshot", "A snapshot of a graph with one node.",
     SNAPSHOT, None, SNAPSHOT_A, snapshot_name(SNAPSHOT_A, 1)),
]

SEALED = {}


def content_json(content):
    if len(content) > MAX_HEX:
        assert content == pattern(len(content))
        return {"patternLength": len(content), "sha256": sha256(content).hex()}
    return {"hex": content.hex()}


def envelope_json(name, note, kind, given_salt, content, object_name):
    used_salt = given_salt or salt(name)
    sealed = seal(GRAPH, kind, used_salt, content)
    padded = padme(len(content) + 8)
    assert len(sealed) == HEADER + padded + 16 * -(-padded // CHUNK)
    SEALED[name] = sealed
    out = {
        "name": name,
        "note": note,
        "kind": kind,
        "salt": used_salt.hex(),
        "content": content_json(content),
        "objectName": object_name,
        "length": len(sealed),
        "sha256": sha256(sealed).hex(),
    }
    if len(sealed) <= MAX_HEX:
        out["envelope"] = sealed.hex()
    return out


# --- Objects that a reader refuses -------------------------------------------


def whole(data):
    return [{"hex": data.hex()}]


def cut(name, offset, length):
    assert 0 <= offset and offset + length <= len(SEALED[name])
    return {"from": name, "offset": offset, "length": length}


def chunks_of(name, *indexes):
    """The header of an envelope, then the given sealed chunks of it."""
    size = len(SEALED[name])
    parts = [cut(name, 0, HEADER)]
    for i in indexes:
        offset = HEADER + i * SEALED_CHUNK
        parts.append(cut(name, offset, min(SEALED_CHUNK, size - offset)))
    return parts


def flipped(data, index):
    out = bytearray(data)
    out[index] ^= 1
    return bytes(out)


def refused():
    small = SEALED["blob-one-byte"]
    small_name = blob_name(b"a")
    several = "blob-several-chunks"
    several_name = blob_name(SEVERAL)
    full_name = blob_name(FULL_CHUNK)
    one = SEALED["segment-one-operation"]
    one_tag = GRAPH.tag(SEGMENT, SEGMENT_ONE)[:16].hex()

    def small_with(**options):
        return whole(seal_framed(GRAPH, BLOB, salt("bad frame"), frame(b"a", **options)))

    def case(name, note, step, object_name, pieces, outcome="junk"):
        return {"name": name, "note": note, "outcome": outcome, "step": step,
                "objectName": object_name, "pieces": pieces}

    return [
        case("empty-object", "No bytes at all.", 1, small_name, whole(b"")),
        case("too-short", "One byte shorter than the shortest length allowed.",
             1, small_name, whole(small[: HEADER + 8 + 15])),
        case("wrong-magic", "The first byte is changed.",
             1, small_name, whole(flipped(small, 0))),
        case("envelope-version-2", "Sealed correctly under version 2. It is junk, "
             "not a sign that an upgrade is needed.", 2, small_name,
             whole(seal(GRAPH, BLOB, salt("version 2"), b"a", version=2))),
        case("wrong-kind", "A segment's envelope under a blob's name.",
             3, small_name, whole(one)),
        case("unknown-key-id", "Sealed with another key for the same graph id.",
             4, small_name, whole(seal(OTHER_KEY, BLOB, salt("other key"), b"a"))),
        case("another-graph", "Sealed for another graph id with the same key, "
             "which gives another key id.", 4, small_name,
             whole(seal(OTHER_GRAPH, BLOB, salt("other graph"), b"a"))),
        case("flipped-tag", "The last bit of the tag is changed.",
             5, small_name, whole(flipped(small, -1))),
        case("flipped-ciphertext", "A bit of the first ciphertext byte is changed.",
             5, small_name, whole(flipped(small, HEADER))),
        case("flipped-salt", "The salt gives another object key.",
             5, small_name, whole(flipped(small, 21))),
        case("dropped-chunk", "Chunk 1 is missing.",
             5, several_name, chunks_of(several, 0, 2, 3, 4)),
        case("repeated-chunk", "Chunk 1 comes twice.",
             5, several_name, chunks_of(several, 0, 1, 1, 2, 3, 4)),
        case("swapped-chunks", "Chunks 1 and 2 are swapped.",
             5, several_name, chunks_of(several, 0, 2, 1, 3, 4)),
        case("cut-at-chunk-boundary", "The last chunk is missing.",
             5, several_name, chunks_of(several, 0, 1, 2, 3)),
        case("extra-chunk", "Another chunk follows the last one.", 5, full_name,
             chunks_of("blob-one-chunk", 0) + chunks_of(several, 4)[1:]),
        case("early-last-flag", "Chunk 0 is sealed as the last chunk.", 5, several_name,
             chunks_of("blob-one-chunk", 0) + chunks_of(several, 1, 2, 3, 4)[1:]),
        case("empty-last-chunk", "A full chunk that isn't the last, then a last "
             "chunk that holds no bytes.", 5, full_name,
             chunks_of("blob-one-chunk")
             + whole(seal_chunks(GRAPH, BLOB, SHARED_SALT, [frame(FULL_CHUNK), b""])[HEADER:])),
        case("nonzero-padding", "The padding byte is 1.",
             5, small_name, small_with(fill=1)),
        case("wrong-padded-length", "Padded to 16 bytes instead of 10.",
             5, small_name, small_with(padded=16)),
        case("content-length-too-large", "L is 1000 in a framed plaintext of 10 bytes.",
             5, small_name, small_with(length=1000)),
        case("content-length-overflows", "L is 2^64 - 1, so L + 8 overflows 64 bits.",
             5, small_name, small_with(length=2**64 - 1)),
        case("blob-under-another-name", "A valid blob under another blob's name.",
             6, blob_name(b""), whole(small)),
        case("segment-with-another-tag", "A valid segment under the tag of another.",
             6, segment_name(SEGMENT_TWO, DEV_A, 1, 1), whole(one)),
        case("status-of-another-device", "A valid status under another device's name.",
             6, status_name(DEV_B), whole(SEALED["status"])),
        case("snapshot-with-another-tag", "A valid snapshot under another tag.",
             6, snapshot_name(SNAPSHOT_A + b"\0", 1), whole(SEALED["snapshot"])),
        case("status-of-another-graph", "Sealed with this graph's keys, but the "
             "plaintext names another graph id.", 6, status_name(DEV_A),
             whole(seal(GRAPH, STATUS, salt("other status"),
                        cbor([1, OTHER_GRAPH.id, *cbor2.loads(STATUS_A)[2:]])))),
        case("directory-of-another-graph", "Sealed with this graph's keys, but the "
             "plaintext names another graph id.", 6, DIRECTORY_NAME,
             whole(seal(GRAPH, DIRECTORY, salt("other directory"),
                        directory([DEV_A], graph=OTHER_GRAPH)))),
        case("segment-of-another-device", "The tag is right, so the envelope opens. "
             "The segment's own checks refuse it.", None,
             f"ops/v1/{DEV_B.hex()}/{1:020}-{1:020}-{one_tag}.seg", whole(one),
             "invalid-segment"),
        case("segment-of-another-range", "As above, with another seq range.", None,
             f"ops/v1/{DEV_A.hex()}/{2:020}-{1:020}-{one_tag}.seg", whole(one),
             "invalid-segment"),
    ]


# --- Names and key codes -----------------------------------------------------


def names_json():
    return {
        "contentTags": [
            {"kind": kind, "content": content.hex(), "tag": GRAPH.tag(kind, content).hex()}
            for kind, content in [
                (SEGMENT, SEGMENT_ONE), (SEGMENT, SEGMENT_TWO),
                (SNAPSHOT, SNAPSHOT_A),
            ]
        ],
        "blobTags": [
            {"hash": sha256(c).hex(), "tag": GRAPH.tag(BLOB, sha256(c)).hex()}
            for c in (b"", b"a", FULL_CHUNK, SEVERAL)
        ],
    }


ALPHABET = "0123456789abcdefghjkmnpqrstvwxyz"


def key_code(key):
    data = key + sha256(key)[:2]
    bits = int.from_bytes(data, "big") << 3
    chars = "".join(ALPHABET[bits >> (5 * i) & 31] for i in reversed(range(55)))
    return "gk1-" + "-".join(chars[i : i + 5] for i in range(0, 55, 5))


def replaced(code, index):
    """The code with one character replaced by the next in the alphabet."""
    index %= len(code)
    char = ALPHABET[ALPHABET.index(code[index]) + 1]
    return code[:index] + char + code[index + 1 :]


def key_codes_json():
    code = key_code(GRAPH.key)
    body = code[4:]
    assert "0" in body and "1" in body
    return {
        "key": GRAPH.key.hex(),
        "code": code,
        "accepted": [
            {"name": "upper-case", "code": code.upper()},
            {"name": "spaces", "code": code.replace("-", " - ")},
            {"name": "no-hyphens", "code": code.replace("-", "")},
            {"name": "o-and-i", "code": "gk1-" + body.replace("0", "o").replace("1", "i")},
            {"name": "o-and-l", "code": "gk1-" + body.replace("0", "O").replace("1", "l")},
        ],
        "refused": [
            {"name": "wrong-key-character", "code": replaced(code, 4)},
            {"name": "wrong-check-character", "code": replaced(code, -2)},
            {"name": "spare-bits-not-zero", "code": replaced(code, -1)},
            {"name": "too-short", "code": code[:-1]},
            {"name": "too-long", "code": code + "0"},
            {"name": "letter-outside-alphabet", "code": code[:-1] + "u"},
        ],
    }


PADME = [8, 9, 15, 16, 17, 255, 256, 257, 511, 512, 4096, 65535, 65536, 65537,
         4 * 2**20, 4 * 2**20 + 1, 2**31 + 1]


def main():
    envelopes = [envelope_json(*e) for e in ENVELOPES]
    json.dump({
        "graph": GRAPH.json(),
        "otherGraphs": [OTHER_KEY.json(), OTHER_GRAPH.json()],
        "padme": [[n, padme(n)] for n in PADME],
        "names": names_json(),
        "envelopes": envelopes,
        "refused": refused(),
        "keyCodes": key_codes_json(),
    }, sys.stdout, indent=1, ensure_ascii=False)
    print()


if __name__ == "__main__":
    main()
