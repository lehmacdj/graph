#!/usr/bin/env -S uv run --script
# /// script
# requires-python = ">=3.11"
# dependencies = ["cbor2==6.1.5", "cryptography==50.0.2"]
# ///
"""Generate encryption.json, the test vectors of
docs/storage-sync-next/encryption.md and of the statuses and the directory in
devices-and-the-directory.md.

Independent of the Swift and Haskell implementations, which must reproduce
the bytes. Run: ./generate-encryption.py > encryption.json
"""

import hashlib
import json
import math
import re
import struct
import sys

import cbor2
from cryptography.hazmat.primitives import hashes, hmac
from cryptography.hazmat.primitives.ciphers.aead import ChaCha20Poly1305
from cryptography.hazmat.primitives.kdf.hkdf import HKDF

SEGMENT, BLOB, STATUS, DIRECTORY = 1, 2, 5, 6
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


# --- Reading CBOR ------------------------------------------------------------


class Malformed(Exception):
    pass


class Map(dict):
    """A map by its encoded keys. `raw` has the encoded values."""

    def __init__(self):
        self.raw = {}


# A float, a tag, or a simple value other than false, true and null.
OTHER = object()


class Reader:
    """Reads the deterministic encoding of operations.md, and nothing else."""

    def __init__(self, data):
        self.data, self.at = data, 0

    def take(self, n):
        if n > len(self.data) - self.at:
            raise Malformed("ends early")
        self.at += n
        return self.data[self.at - n : self.at]

    def head(self):
        first = self.take(1)[0]
        major, info = first >> 5, first & 31
        if info < 24:
            return major, info, info
        if info > 27:
            raise Malformed("indefinite or reserved")
        width = 1 << (info - 24)
        n = int.from_bytes(self.take(width), "big")
        if major != 7 and n < (24 if width == 1 else 1 << (4 * width)):
            raise Malformed("not the shortest form")
        return major, info, n

    def item(self, level=1):
        """One item. A container has this level, and its items the next one."""
        major, info, n = self.head()
        if major == 0:
            return n
        if major == 1:
            return -1 - n
        if major == 2:
            return self.take(n)
        if major == 3:
            try:
                return self.take(n).decode("utf-8")
            except UnicodeDecodeError:
                raise Malformed("not UTF-8") from None
        if major == 7:
            return self.simple(info, n)
        if level > 16:
            raise Malformed("nested too deep")
        if major == 4:
            return [self.item(level + 1) for _ in range(n)]
        if major == 6:
            self.item(level + 1)
            return OTHER
        out, last = Map(), b""
        for _ in range(n):
            start = self.at
            self.item(level + 1)
            key = self.data[start : self.at]
            if key <= last:
                raise Malformed("keys not ascending")
            last, start = key, self.at
            out[key] = self.item(level + 1)
            out.raw[key] = self.data[start : self.at]
        return out

    def simple(self, info, n):
        if info == 24 and n < 32:
            raise Malformed("not the shortest form")
        if info in (26, 27):
            long, short, dropped = (">f", ">e", 13) if info == 26 else (">d", ">f", 29)
            value = struct.unpack(long, n.to_bytes(struct.calcsize(long), "big"))[0]
            try:
                shorter = (n % (1 << dropped) == 0 if math.isnan(value) else
                           struct.unpack(short, struct.pack(short, value))[0] == value)
            except OverflowError:
                shorter = False
            if shorter:
                raise Malformed("not the shortest form")
        return {20: False, 21: True, 22: None}.get(info, OTHER)


def decode(data):
    reader = Reader(data)
    value = reader.item()
    if reader.at != len(data):
        raise Malformed("bytes after the end")
    return value


def format_version(data):
    """Element 0 of a plaintext, or None if it isn't an array that starts with a
    uint. Only the array's header and the version are read."""
    reader = Reader(data)
    try:
        major, _, count = reader.head()
        if major != 4 or count == 0:
            return None
        major, _, version = reader.head()
        return version if major == 0 else None
    except Malformed:
        return None


def is_bytes(value, length):
    return type(value) is bytes and len(value) == length


def is_uint(value, below=2**63):
    return type(value) is int and 0 <= value < below


def is_wall(value):
    return type(value) is int and -(2**63) <= value < 2**63


def ascending(values):
    """Sorted and without duplicates."""
    return all(a < b for a, b in zip(values, values[1:]))


# --- Keys --------------------------------------------------------------------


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


def seal_chunks(graph, kind, salt, object_name, chunks, version=1, bound=None):
    """`bound` breaks the format's rules: it is authenticated in place of the name."""
    header = b"gso" + bytes([version, kind]) + graph.key_id + salt
    assert len(header) == HEADER
    cipher = ChaCha20Poly1305(hmac256(graph.encryption_key, bytes([kind]) + salt))
    associated = header + (object_name.encode("ascii") if bound is None else bound)
    out = header
    for i, chunk in enumerate(chunks):
        last = i == len(chunks) - 1
        out += cipher.encrypt(i.to_bytes(11, "big") + bytes([last]), chunk, associated)
    return out


def seal_framed(graph, kind, salt, object_name, framed, version=1, bound=None):
    chunks = [framed[i : i + CHUNK] for i in range(0, len(framed), CHUNK)]
    return seal_chunks(graph, kind, salt, object_name, chunks, version, bound)


def seal(graph, kind, salt, object_name, content, version=1, bound=None):
    return seal_framed(graph, kind, salt, object_name, frame(content), version, bound)


def salt(name):
    return sha256(b"salt of " + name.encode())


# --- Object names, relative to <prefix>/<graph id hex>/ -----------------------


def blob_name(content, graph=GRAPH):
    return "blobs/v1/" + graph.tag(BLOB, sha256(content)).hex()


def segment_name(content, device, first, last, graph=GRAPH):
    tag = graph.tag(SEGMENT, content)[:16].hex()
    return f"ops/v1/{device.hex()}/{last:020}-{first:020}-{tag}.seg"


def status_name(device):
    return "devices/v1/" + device.hex()


# --- Contents ----------------------------------------------------------------


def change(device, action, random, previous=None):
    return {0: 1, 1: device, 3: 1760000000000, 4: 0, 5: [action], 7: random,
            8: "ge 1.4.2", 9: 540,
            **({} if previous is None else {2: previous})}


def change_id(change):
    """The id of a change, which is given as its map."""
    def hashed(a):
        if isinstance(a, dict) and a.get(0) == 5 and isinstance(a.get(4), bytes):
            return {**a, 4: sha256(a[4])}
        return a

    actions = sha256(b"".join(cbor(hashed(a)) for a in change[5]))
    return sha256(cbor({**change, 5: actions}))[:16]


def segment(device, first, changes, graph=GRAPH):
    last = first + len(changes) - 1
    return cbor([1, graph.id, device, first, last, [cbor(c) for c in changes]])


def status(device, count, last_ids, *later, retired=None, graph=GRAPH):
    return cbor([1, graph.id, device, count, sorted(last_ids), "Test device",
                 "vectors 1", retired, *later])


def directory(devices, *later, graph=GRAPH):
    return cbor([1, graph.id, sorted(devices), *later])


def pattern(length):
    return (bytes(range(251)) * (length // 251 + 1))[:length]


def piece_bytes(piece):
    if "patternLength" in piece:
        return pattern(piece["patternLength"])
    if "repeat" in piece:
        return bytes.fromhex(piece["repeat"]) * piece["count"]
    if "numbersBelow" in piece:
        before, after = (bytes.fromhex(piece[key]) for key in ("before", "after"))
        return b"".join(before + i.to_bytes(8, "big") + after
                        for i in range(piece["numbersBelow"]))
    return bytes.fromhex(piece["hex"])


def in_pieces(data, pieces):
    assert data == b"".join(map(piece_bytes, pieces))
    return {"pieces": pieces, "length": len(data), "sha256": sha256(data).hex()}


def around(data, run):
    """Bytes with one long run, which the piece gives."""
    start, found = data.index(piece_bytes(run)), len(piece_bytes(run))
    return in_pieces(data, [{"hex": data[:start].hex()}, run,
                            {"hex": data[start + found :].hex()}])


ADD_NODE = {0: 3, 1: NODE}
ADD_EDGE = {0: 1, 1: ORIGIN, 2: LABEL, 3: NODE}
CHANGE_ONE = change(DEV_A, ADD_NODE, bytes(range(8)))
CHANGE_TWO = change(DEV_B, ADD_NODE, bytes(range(8, 16)))
CHANGE_THREE = change(DEV_B, ADD_EDGE, bytes(range(16, 24)), change_id(CHANGE_TWO))
ID_ONE, ID_THREE = change_id(CHANGE_ONE), change_id(CHANGE_THREE)

SEGMENT_ONE = segment(DEV_A, 1, [CHANGE_ONE])
SEGMENT_TWO = segment(DEV_B, 7, [CHANGE_TWO, CHANGE_THREE])
RETIRED = [1760000005000, DEV_A]
STATUS_A = status(DEV_A, 1, [ID_ONE, ID_THREE])
STATUS_RETIRED = status(DEV_B, 8, [ID_THREE], retired=RETIRED)

# A status or the directory is at most this long, sealed.
RECORD_LIMIT = 2**20


def status_of_length(length):
    """A status with a name that makes it this long, and its long run."""
    def named(n):
        return cbor([1, GRAPH.id, DEV_A, 0, [], "a" * n, "", None])

    count = length - (len(named(2**20)) - 2**20)
    content = named(count)
    assert len(content) == length
    return content, {"repeat": b"a".hex(), "count": count}


# Padded lengths of this size are multiples of 16 KiB, so one byte more makes an
# envelope longer than the limit.
LARGEST_STATUS, LARGEST_RUN = status_of_length(63 * 2**14 - 8)
TOO_LONG_STATUS, TOO_LONG_RUN = status_of_length(63 * 2**14 - 7)

DIRECTORY_NAME = "devices/v1/directory"
DIRECTORY_ONE = directory([DEV_A])
DIRECTORY_LATER = directory([DEV_B, DEV_A], {"later": 1})


def directory_of(count):
    """A directory with this many devices, and its long run."""
    content = directory([i.to_bytes(16, "big") for i in range(count)])
    return content, {"numbersBelow": count, "before": "50" + "00" * 8, "after": ""}


LARGEST_DIRECTORY, LARGEST_DEVICES = directory_of(60_715)
TOO_LONG_DIRECTORY, TOO_MANY_DEVICES = directory_of(60_716)

# The largest content whose framed plaintext is exactly one chunk.
FULL_CHUNK = pattern(CHUNK - 8)
SEVERAL = pattern(300 * 1024)
MANY = pattern(17_000_000)

ENVELOPES = [
    # name, note, kind, content, object name, long run of the content
    ("segment-one-operation", "A segment of one operation.",
     SEGMENT, SEGMENT_ONE, segment_name(SEGMENT_ONE, DEV_A, 1, 1)),
    ("segment-two-operations", "A segment of two operations at the positions 7 and 8.",
     SEGMENT, SEGMENT_TWO, segment_name(SEGMENT_TWO, DEV_B, 7, 8)),
    ("blob-empty", "A blob of 0 bytes.", BLOB, b"", blob_name(b"")),
    ("blob-one-byte", "A blob of 1 byte, padded by 1.",
     BLOB, b"a", blob_name(b"a")),
    ("blob-one-chunk", "The framed plaintext is exactly one chunk.",
     BLOB, FULL_CHUNK, blob_name(FULL_CHUNK)),
    ("blob-one-chunk-and-a-byte", "One byte more, which needs a second chunk.",
     BLOB, pattern(CHUNK - 7), blob_name(pattern(CHUNK - 7))),
    ("blob-several-chunks", "300 KiB in five chunks, the last one partial.",
     BLOB, SEVERAL, blob_name(SEVERAL)),
    ("blob-many-chunks", "17 MB in more than 255 chunks, so that the number "
     "of a chunk takes two bytes.", BLOB, MANY, blob_name(MANY)),
    ("status", "The status of a live device.",
     STATUS, STATUS_A, status_name(DEV_A)),
    ("status-retired", "The status of a retired device.",
     STATUS, STATUS_RETIRED, status_name(DEV_B)),
    ("largest-status", "A status whose envelope is the longest that is no longer than "
     "1 MiB. One byte more is status-over-1-MiB.",
     STATUS, LARGEST_STATUS, status_name(DEV_A), LARGEST_RUN),
    ("directory-one-device", "The directory as its creator writes it.",
     DIRECTORY, DIRECTORY_ONE, DIRECTORY_NAME),
    ("directory-later-element", "Two devices and an element that version 1 "
     "doesn't know. A reader ignores it, and a rewrite keeps it.",
     DIRECTORY, DIRECTORY_LATER, DIRECTORY_NAME),
    ("largest-directory", "As many devices as fit into 1 MiB, 60,715. One more is "
     "directory-over-1-MiB.",
     DIRECTORY, LARGEST_DIRECTORY, DIRECTORY_NAME, LARGEST_DEVICES),
    ("status-newer-version", "A status of format version 2 in another layout. "
     "It opens, and the reader reports that an upgrade is needed.",
     STATUS, cbor([2, "another layout"]), status_name(DEV_A)),
    ("directory-newer-version", "The same for the directory.",
     DIRECTORY, cbor([2, "another layout"]), DIRECTORY_NAME),
]

SEALED = {}


def content_json(content, *run):
    if run:
        return around(content, *run)
    if len(content) > MAX_HEX:
        assert content == pattern(len(content))
        return {"patternLength": len(content), "sha256": sha256(content).hex()}
    return {"hex": content.hex()}


def envelope_json(name, note, kind, content, object_name, *run):
    sealed = seal(GRAPH, kind, salt(name), object_name, content)
    padded = padme(len(content) + 8)
    assert len(sealed) == HEADER + padded + 16 * -(-padded // CHUNK)
    assert kind not in (STATUS, DIRECTORY) or len(sealed) <= RECORD_LIMIT
    SEALED[name] = sealed
    out = {
        "name": name,
        "note": note,
        "kind": kind,
        "salt": salt(name).hex(),
        "content": content_json(content, *run),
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


def sealing(used_salt, kind, object_name, content, *run):
    """An envelope that is too long to give, by what it seals."""
    sealed = seal(GRAPH, kind, used_salt, object_name, content)
    assert len(sealed) > MAX_HEX
    return [{"sealed": {
        "kind": kind, "salt": used_salt.hex(), "objectName": object_name,
        "content": content_json(content, *run),
        "length": len(sealed), "sha256": sha256(sealed).hex()}}]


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
    # A writer never repeats a salt. Here it lets one envelope take a chunk of
    # another, so that only the nonce or the name is wrong.
    several_salt, full_salt = salt(several), salt("blob-one-chunk")
    two = "blob-one-chunk-and-a-byte"
    two_content = pattern(CHUNK - 7)
    one = SEALED["segment-one-operation"]
    # The tag of its content, with another device or range.
    of_another_device = segment_name(SEGMENT_ONE, DEV_B, 1, 1)
    of_another_range = segment_name(SEGMENT_ONE, DEV_A, 1, 2)
    with_another_tag = segment_name(SEGMENT_TWO, DEV_A, 1, 1)

    def small_with(**options):
        return whole(seal_framed(GRAPH, BLOB, salt("bad frame"), small_name,
                                 frame(b"a", **options)))

    def small_bound_to(name, bound):
        return whole(seal(GRAPH, BLOB, salt(name), small_name, b"a", bound=bound))

    def segment_for(object_name):
        return whole(seal(GRAPH, SEGMENT, salt("segment-one-operation"), object_name,
                          SEGMENT_ONE))

    def case(name, note, step, object_name, pieces, outcome="junk"):
        return {"name": name, "note": note, "outcome": outcome, "step": step,
                "objectName": object_name, "pieces": pieces}

    return [
        case("empty-object", "No bytes at all.", 1, small_name, whole(b"")),
        case("too-short", "One byte shorter than the shortest length allowed.",
             1, small_name, whole(small[: HEADER + 8 + 15])),
        case("wrong-magic", "The first byte is changed.",
             1, small_name, whole(flipped(small, 0))),
        case("status-over-1-MiB", "A valid status whose envelope is longer than "
             "1 MiB, which isn't fetched.", 1, status_name(DEV_A),
             sealing(salt("status over 1 MiB"), STATUS, status_name(DEV_A),
                     TOO_LONG_STATUS, TOO_LONG_RUN)),
        case("directory-over-1-MiB", "The same for the directory, with 60,716 devices.",
             1, DIRECTORY_NAME, sealing(salt("directory over 1 MiB"), DIRECTORY,
                                        DIRECTORY_NAME, TOO_LONG_DIRECTORY,
                                        TOO_MANY_DEVICES)),
        case("envelope-version-2", "Sealed correctly under version 2. It is junk, "
             "not a sign that an upgrade is needed.", 2, small_name,
             whole(seal(GRAPH, BLOB, salt("version 2"), small_name, b"a", version=2))),
        case("wrong-kind", "A segment's envelope under a blob's name.",
             3, small_name, whole(one)),
        case("wrong-kind-for-a-status", "The directory's envelope under a status's "
             "name.", 3, status_name(DEV_A), whole(SEALED["directory-one-device"])),
        case("unknown-key-id", "Sealed with another key for the same graph id.",
             4, small_name, whole(seal(OTHER_KEY, BLOB, salt("other key"), small_name, b"a"))),
        case("another-graph", "Sealed for another graph id with the same key, "
             "which gives another key id.", 4, small_name,
             whole(seal(OTHER_GRAPH, BLOB, salt("other graph"), small_name, b"a"))),
        case("status-of-another-key", "A status that was sealed with another key is "
             "junk. Only for the directory does the engine stop.",
             4, status_name(DEV_A),
             whole(seal(OTHER_KEY, STATUS, salt("other key"), status_name(DEV_A),
                        STATUS_A))),
        case("status-of-another-key-as-the-directory", "The same under the "
             "directory's name, which is junk too, since the kind comes before the "
             "key.", 3, DIRECTORY_NAME,
             whole(seal(OTHER_KEY, STATUS, salt("other key"), DIRECTORY_NAME, STATUS_A))),
        case("directory-of-another-key", "A directory that was sealed with another "
             "key. It isn't junk: the engine stops and leaves it alone.",
             4, DIRECTORY_NAME,
             whole(seal(OTHER_KEY, DIRECTORY, salt("other key"), DIRECTORY_NAME,
                        DIRECTORY_ONE)),
             "another-key"),
        case("directory-of-another-key-version-2", "The same with envelope version 2, "
             "which is junk, since the version comes before the key.",
             2, DIRECTORY_NAME,
             whole(seal(OTHER_KEY, DIRECTORY, salt("other key"), DIRECTORY_NAME,
                        DIRECTORY_ONE, version=2))),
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
        case("extra-chunk", "Another chunk follows the last one. It is sealed as chunk 1 "
             "and as the last.", 5, full_name,
             chunks_of("blob-one-chunk", 0)
             + whole(seal(GRAPH, BLOB, full_salt, full_name,
                          two_content)[HEADER + SEALED_CHUNK :])),
        case("early-last-flag", "Chunk 0 is sealed as the last chunk.", 5, several_name,
             sealing(several_salt, BLOB, several_name, FULL_CHUNK)
             + chunks_of(several, 1, 2, 3, 4)[1:]),
        case("empty-last-chunk", "A full chunk that isn't the last, then a last "
             "chunk that holds no bytes.", 5, full_name,
             chunks_of("blob-one-chunk")
             + whole(seal_chunks(GRAPH, BLOB, full_salt, full_name,
                                 [frame(FULL_CHUNK), b""])[HEADER:])),
        case("nonzero-padding", "The padding byte is 1.",
             5, small_name, small_with(fill=1)),
        case("wrong-padded-length", "Padded to 16 bytes instead of 10.",
             5, small_name, small_with(padded=16)),
        case("content-length-too-large", "L is 1000 in a framed plaintext of 10 bytes.",
             5, small_name, small_with(length=1000)),
        case("content-length-overflows", "L is 2^64 - 1, so L + 8 overflows 64 bits.",
             5, small_name, small_with(length=2**64 - 1)),
        case("sealed-without-a-name", "Only the header is authenticated.",
             5, small_name, small_bound_to("no name", b"")),
        case("sealed-with-the-whole-key", "The name begins after the graph id, not "
             "before it.", 5, small_name,
             small_bound_to("whole key", f"{GRAPH.id.hex()}/{small_name}".encode())),
        case("sealed-with-a-leading-slash", "Nor with the slash.",
             5, small_name, small_bound_to("slash", f"/{small_name}".encode())),
        case("moved-blob", "A valid blob under another blob's name.",
             5, blob_name(b""), whole(small)),
        case("moved-large-blob", "The same in five chunks. The first one already "
             "doesn't open.", 5, small_name, chunks_of(several, 0, 1, 2, 3, 4)),
        case("chunk-of-another-name", "The last chunk is from an envelope with the same "
             "salt and content, sealed for another name. The first one opens.",
             5, blob_name(two_content),
             chunks_of(two, 0)
             + whole(seal(GRAPH, BLOB, salt(two), small_name,
                          two_content)[HEADER + SEALED_CHUNK :])),
        case("moved-segment-to-another-tag", "A valid segment under the tag of another.",
             5, with_another_tag, whole(one)),
        case("moved-segment-to-another-device", "A valid segment under another "
             "device's log. Its tag is right.", 5, of_another_device, whole(one)),
        case("moved-segment-to-another-range", "A valid segment under another last "
             "position. Its tag is right.", 5, of_another_range, whole(one)),
        case("moved-status", "A valid status under another device's name.",
             5, status_name(DEV_B), whole(SEALED["status"])),
        case("moved-status-of-a-newer-version", "A status of format version 2 under "
             "another device's name. No upgrade is asked for.",
             5, status_name(DEV_B), whole(SEALED["status-newer-version"])),
        case("blob-under-another-name", "Sealed for this name, which isn't that of "
             "the content.", 6, blob_name(b""),
             whole(seal(GRAPH, BLOB, salt("other blob"), blob_name(b""), b"a"))),
        case("segment-with-another-tag", "The same for a segment.",
             6, with_another_tag, segment_for(with_another_tag)),
        case("status-of-another-device", "Sealed for this name, but the plaintext "
             "names another device.", 6, status_name(DEV_B),
             whole(seal(GRAPH, STATUS, salt("status of another"), status_name(DEV_B),
                        STATUS_A))),
        case("status-of-another-graph", "Sealed with this graph's keys, but the "
             "plaintext names another graph id.", 6, status_name(DEV_A),
             whole(seal(GRAPH, STATUS, salt("other status"), status_name(DEV_A),
                        status(DEV_A, 1, [ID_ONE, ID_THREE], graph=OTHER_GRAPH)))),
        case("directory-of-another-graph", "Sealed with this graph's keys, but the "
             "plaintext names another graph id.", 6, DIRECTORY_NAME,
             whole(seal(GRAPH, DIRECTORY, salt("other directory"), DIRECTORY_NAME,
                        directory([DEV_A], graph=OTHER_GRAPH)))),
        case("segment-of-another-device", "It was sealed for this name and the tag is "
             "right, so the envelope opens. The segment's own checks refuse it. The salt "
             "and the content are those of segment-one-operation, and the bytes differ.",
             None, of_another_device, segment_for(of_another_device), "invalid-segment"),
        case("segment-of-another-range", "As above, with another last position.", None,
             of_another_range, segment_for(of_another_range), "invalid-segment"),
    ]


# --- Statuses and directories ------------------------------------------------


def nested(depth):
    return 0 if depth == 0 else [nested(depth - 1)]


# Plaintexts of a segment, a status or the directory that the format version
# alone decides: name, note, outcome, bytes.
VERSION_CASES = [
    ("version-2-alone", "An array of the version and nothing else.",
     "newer-version", cbor([2])),
    ("version-largest", "The largest uint, 2^64 - 1.", "newer-version",
     cbor([2**64 - 1])),
    ("version-2-trailing-byte", "Nothing after an unknown version is checked, so a "
     "byte after the array doesn't matter.", "newer-version", cbor([2, "later"]) + b"\0"),
    ("version-2-cut", "Two of the three elements are missing.", "newer-version",
     bytes.fromhex("8302")),
    ("version-2-count-too-large", "2^40 elements are announced.", "newer-version",
     bytes.fromhex("9b000001000000000002")),
    ("version-2-long-form", "Element 1 isn't in shortest form.", "newer-version",
     bytes.fromhex("82021801")),
    ("version-2-indefinite", "Element 1 has an indefinite length.", "newer-version",
     bytes.fromhex("82029fff")),
    ("version-2-reserved", "Element 1 starts with a byte that CBOR reserves.",
     "newer-version", bytes.fromhex("82021c")),
    ("version-2-depth-17", "Element 1 is nested too deep.", "newer-version",
     cbor([2, nested(16)])),
    ("version-2-in-two-bytes", "The version itself must be in shortest form.",
     "invalid", bytes.fromhex("811802")),
    ("version-2-long-form-header", "So must the header of the array.", "invalid",
     bytes.fromhex("980102")),
    ("version-2-indefinite-array", "The array must have a definite length.",
     "invalid", bytes.fromhex("9f02ff")),
    ("version-2-in-a-tag", "An array in a tag isn't an array.", "invalid",
     bytes.fromhex("c18102")),
    ("version-negative", "A version that is negative.", "invalid", cbor([-1])),
    ("version-float", "A version that is a float.", "invalid", cbor([2.0])),
    ("version-missing", "The array ends before the version.", "invalid",
     bytes.fromhex("81")),
    ("no-elements", "An empty array.", "invalid", cbor([])),
    ("empty", "No bytes.", "invalid", b""),
]


def later_json(items):
    return [cbor(item).hex() for item in items]


def status_outcome(content, device):
    version = format_version(content)
    if version not in (None, 1):
        return "newer-version"
    try:
        v = decode(content)
    except Malformed:
        return "invalid"
    if version is None or len(v) < 8:
        return "invalid"
    graph, named, count, last_ids, name, program, retired = v[1:8]
    valid = (
        graph == GRAPH.id and named == device and is_uint(count)
        and type(last_ids) is list and all(is_bytes(i, 16) for i in last_ids)
        and ascending(last_ids)
        and all(type(text) is str and "\0" not in text for text in (name, program))
        and (retired is None or type(retired) is list and len(retired) == 2
             and is_wall(retired[0]) and is_bytes(retired[1], 16)))
    return "valid" if valid else "invalid"


def statuses_json():
    live = [1, GRAPH.id, DEV_A, 1, sorted([ID_ONE, ID_THREE]), "Test device",
            "vectors 1", None]
    later = [{"later": [2**64 - 1, 1.5]}, "a\0b"]

    def replaced(index, value):
        return cbor(live[:index] + [value] + live[index + 1 :])

    # One more than a writer names.
    many = 50_001
    many_ids = {"numbersBelow": many, "before": "50" + "00" * 8, "after": ""}

    cases = [
        ("live", "The status of a live device.", "valid", STATUS_A),
        ("retired", "The status of a retired device.", "valid", STATUS_RETIRED),
        ("first", "The status of a device that has uploaded nothing.", "valid",
         status(DEV_A, 0, [])),
        ("empty-texts", "Texts can be empty.", "valid", cbor(live[:5] + ["", "", None])),
        ("text-not-ascii", "A name outside ASCII.", "valid",
         replaced(5, "Caf" + chr(0xE9) + " " + chr(0x1F4BB))),
        ("largest-integers", "The largest count and retirement time.", "valid",
         status(DEV_A, 2**63 - 1, [], retired=[2**63 - 1, DEV_B])),
        ("retired-at-smallest-time", "A retirement at -2^63.", "valid",
         status(DEV_A, 1, [], retired=[-(2**63), DEV_B])),
        ("later-elements", "Two elements that version 1 doesn't know. The checks of "
         "the known elements don't hold for them.", "valid",
         status(DEV_A, 1, [ID_ONE, ID_THREE], *later)),
        ("later-elements-retired", "The status later-elements after device B retired "
         "it. Only element 7 differs.", "valid",
         status(DEV_A, 1, [ID_ONE, ID_THREE], *later, retired=[1760000005000, DEV_B])),
        ("later-element-depth-16", "The deepest later element, 15 arrays.", "valid",
         status(DEV_A, 1, [], nested(15))),
        ("50001-ids", "A writer names at most 50,000 last ids, but a reader takes "
         "however many there are.", "valid",
         status(DEV_A, 1, [i.to_bytes(16, "big") for i in range(many)]), many_ids),
        ("another-graph", "Element 1 names another graph.", "invalid",
         replaced(1, OTHER_GRAPH.id)),
        ("another-device", "Element 2 isn't the device of the name.", "invalid",
         replaced(2, DEV_B)),
        ("count-2^63", "Every integer is below 2^63.", "invalid", replaced(3, 2**63)),
        ("count-negative", "The count is unsigned.", "invalid", replaced(3, -1)),
        ("count-text", "A count that is text.", "invalid", replaced(3, "1")),
        ("graph-text", "A graph id that is text.", "invalid", replaced(1, "a" * 16)),
        ("graph-short", "A graph id of 15 bytes.", "invalid",
         replaced(1, GRAPH.id[:15])),
        ("device-text", "A device that is text.", "invalid", replaced(2, "a" * 16)),
        ("device-short", "A device of 15 bytes.", "invalid", replaced(2, DEV_A[:15])),
        ("last-ids-null", "The last ids aren't an array.", "invalid", replaced(4, None)),
        ("last-ids-unsorted", "The last ids are ascending.", "invalid",
         replaced(4, live[4][::-1])),
        ("last-ids-duplicate", "An id is listed once.", "invalid",
         replaced(4, [ID_ONE, ID_ONE])),
        ("last-id-short", "An id of 15 bytes.", "invalid", replaced(4, [ID_ONE[:15]])),
        ("last-id-text", "An id that is text.", "invalid", replaced(4, ["a" * 16])),
        ("name-with-nul", "A name with U+0000.", "invalid", replaced(5, "a\0b")),
        ("name-null", "A name that isn't text.", "invalid", replaced(5, None)),
        ("program-with-nul", "A program with U+0000.", "invalid", replaced(6, "a\0b")),
        ("program-bytes", "A program that isn't text.", "invalid", replaced(6, b"ge")),
        ("retired-false", "A retirement is null or an array.", "invalid",
         replaced(7, False)),
        ("retired-without-device", "A retirement has two elements.", "invalid",
         replaced(7, [1760000005000])),
        ("retired-three-elements", "As above.", "invalid", replaced(7, [*RETIRED, 0])),
        ("retired-by-short", "A device of 15 bytes.", "invalid",
         replaced(7, [1760000005000, DEV_A[:15]])),
        ("retired-time-2^63", "A wall time is below 2^63.", "invalid",
         replaced(7, [2**63, DEV_A])),
        ("retired-time-below-smallest", "A wall time is at least -2^63.", "invalid",
         replaced(7, [-(2**63) - 1, DEV_A])),
        ("seven-elements", "Element 7 is missing.", "invalid", cbor(live[:7])),
        ("version-text", "A version that is text.", "invalid", replaced(0, "1")),
        ("not-an-array", "A map.", "invalid", cbor({0: 1})),
        ("later-element-depth-17", "Later elements keep the depth limit.", "invalid",
         status(DEV_A, 1, [], nested(16))),
        ("long-form-version", "The version in two bytes.", "invalid",
         STATUS_A[:1] + b"\x18\x01" + STATUS_A[2:]),
        ("trailing-byte", "A byte after the array.", "invalid", STATUS_A + b"\0"),
        ("cut", "The last byte is missing.", "invalid", STATUS_A[:-1]),
        ("newer-version", "Format version 2 in another layout. The reader reports "
         "that an upgrade is needed.", "newer-version", cbor([2, "another layout"])),
        ("version-0", "Any uint other than 1 is an unknown version.",
         "newer-version", replaced(0, 0)),
        ("version-2^63", "As above.", "newer-version", replaced(0, 2**63)),
        *VERSION_CASES,
    ]
    out = []
    for name, note, outcome, content, *run in cases:
        device = DEV_B if name == "retired" else DEV_A
        assert status_outcome(content, device) == outcome, name
        vector = {"name": name, "note": note, "outcome": outcome, "device": device.hex(),
                  "objectName": status_name(device),
                  **(around(content, *run) if run else {"cbor": content.hex()})}
        if outcome == "valid":
            v = cbor2.loads(content)
            vector["status"] = {
                "device": v[2].hex(), "count": v[3],
                **({"lastIdsBelow": many} if run else {"lastIds": [i.hex() for i in v[4]]}),
                "name": v[5], "program": v[6],
                "retired": v[7] and [v[7][0], v[7][1].hex()], "later": later_json(v[8:]),
            }
        out.append(vector)
    return out


def directory_outcome(content):
    version = format_version(content)
    if version not in (None, 1):
        return "newer-version"
    try:
        v = decode(content)
    except Malformed:
        return "invalid"
    valid = (version == 1 and len(v) >= 3 and v[1] == GRAPH.id and type(v[2]) is list
             and all(is_bytes(d, 16) for d in v[2]) and ascending(v[2]))
    return "valid" if valid else "invalid"


def directories_json():
    def listing(devices):
        return cbor([1, GRAPH.id, devices])

    cases = [
        ("one-device", "The directory as its creator writes it.", "valid",
         DIRECTORY_ONE),
        ("two-devices", "Ordered by their bytes.", "valid", directory([DEV_B, DEV_A])),
        ("later-element", "Two devices and an element that version 1 doesn't know.",
         "valid", DIRECTORY_LATER),
        ("later-element-joined", "The directory later-element after another device "
         "joined. It keeps the later element.", "valid",
         directory([DEV_B, DEV_A, bytes(range(16))], {"later": 1})),
        ("another-graph", "It names another graph.", "invalid",
         directory([DEV_A], graph=OTHER_GRAPH)),
        ("unsorted", "The devices are ascending.", "invalid", listing([DEV_B, DEV_A])),
        ("duplicate", "A device is listed once.", "invalid", listing([DEV_A, DEV_A])),
        ("device-short", "A device of 15 bytes.", "invalid", listing([DEV_A[:15]])),
        ("device-text", "A device that is text.", "invalid", listing(["a" * 16])),
        ("graph-text", "A graph id that is text.", "invalid",
         cbor([1, "a" * 16, [DEV_A]])),
        ("graph-short", "A graph id of 15 bytes.", "invalid",
         cbor([1, GRAPH.id[:15], [DEV_A]])),
        ("devices-null", "The devices aren't an array.", "invalid", listing(None)),
        ("two-elements", "The devices are missing.", "invalid", cbor([1, GRAPH.id])),
        ("version-text", "A version that is text.", "invalid",
         cbor(["1", GRAPH.id, [DEV_A]])),
        ("not-an-array", "A map.", "invalid", cbor({0: 1})),
        ("trailing-byte", "A byte after the array.", "invalid", DIRECTORY_ONE + b"\0"),
        ("cut", "The last byte is missing.", "invalid", DIRECTORY_ONE[:-1]),
        ("newer-version", "Format version 2 in another layout. The reader reports "
         "that an upgrade is needed.", "newer-version", cbor([2, "another layout"])),
        ("version-0", "Any uint other than 1 is an unknown version.",
         "newer-version", cbor([0, GRAPH.id, [DEV_A]])),
        ("version-2^63", "As above.", "newer-version", cbor([2**63, GRAPH.id, [DEV_A]])),
        ("no-devices", "An empty list is valid. No program writes one.", "valid",
         listing([])),
        ("later-element-depth-16", "The deepest later element, 15 arrays.", "valid",
         directory([DEV_A], nested(15))),
        ("later-element-depth-17", "Later elements keep the depth limit.", "invalid",
         directory([DEV_A], nested(16))),
        ("long-form-version", "The version in two bytes.", "invalid",
         DIRECTORY_ONE[:1] + b"\x18\x01" + DIRECTORY_ONE[2:]),
        *VERSION_CASES,
    ]
    out = []
    for name, note, outcome, content in cases:
        assert directory_outcome(content) == outcome, name
        vector = {"name": name, "note": note, "outcome": outcome,
                  "objectName": DIRECTORY_NAME, "cbor": content.hex()}
        if outcome == "valid":
            v = cbor2.loads(content)
            vector["directory"] = {"devices": [d.hex() for d in v[2]],
                                   "later": later_json(v[3:])}
        out.append(vector)
    return out


# --- Names and key codes -----------------------------------------------------


def segment_names_json():
    cases = [
        ("one-position", "One position.", 1, 1),
        ("range", "The last position comes first in the name.", 7, 12),
        ("largest-position", "Position 2^63 - 1.", 1, 2**63 - 1),
        ("first-0", "Positions are counted from 1.", 0, 1),
        ("both-0", "As above.", 0, 0),
        ("first-above-last", "The first position is greater than the last.", 3, 2),
        ("last-2^63", "Positions are below 2^63.", 1, 2**63),
        ("both-2^63", "As above.", 2**63, 2**63),
        ("last-2^64+1", "It fits 20 digits, but not 64 bits.", 1, 2**64 + 1),
        ("last-largest", "The largest number of 20 digits.", 1, 10**20 - 1),
    ]
    device, one = DEV_A.hex(), f"{1:020}"
    tag = GRAPH.tag(SEGMENT, SEGMENT_ONE)[:16].hex()
    shapes = [
        ("device-uppercase", "All hex is lowercase.",
         f"{device.upper()}/{one}-{one}-{tag}.seg"),
        ("tag-uppercase", "As above.", f"{device}/{one}-{one}-{tag.upper()}.seg"),
        ("tag-not-hex", "A tag prefix with a letter that isn't hex.",
         f"{device}/{one}-{one}-{tag[:-1]}g.seg"),
        ("last-19-digits", "Positions have 20 digits.",
         f"{device}/{one[1:]}-{one}-{tag}.seg"),
        ("first-21-digits", "As above.", f"{device}/{one}-0{one}-{tag}.seg"),
        ("positions-not-padded", "As above.", f"{device}/1-1-{tag}.seg"),
        ("position-with-sign", "20 characters, but one is a plus sign.",
         f"{device}/+{one[1:]}-{one}-{tag}.seg"),
        ("device-short", "A device of 15 bytes.",
         f"{device[2:]}/{one}-{one}-{tag}.seg"),
        ("tag-short", "A tag prefix of 15 bytes.",
         f"{device}/{one}-{one}-{tag[2:]}.seg"),
        ("tag-missing", "No tag prefix.", f"{device}/{one}-{one}.seg"),
        ("no-ending", "The name ends in .seg.", f"{device}/{one}-{one}-{tag}"),
        ("another-ending", "As above.", f"{device}/{one}-{one}-{tag}.seg.tmp"),
        ("ending-uppercase", "As above.", f"{device}/{one}-{one}-{tag}.SEG"),
        ("no-device", "A segment is under its device.", f"{one}-{one}-{tag}.seg"),
        ("another-component", "It is right under its device.",
         f"{device}/more/{one}-{one}-{tag}.seg"),
    ]
    named = [(name, note, segment_name(SEGMENT_ONE, DEV_A, first, last),
              0 < first <= last < 2**63) for name, note, first, last in cases]
    named += [(name, note, "ops/v1/" + rest, False) for name, note, rest in shapes]
    out = []
    for name, note, object_name, valid in named:
        parts = segment_name_parts(object_name)
        assert (parts is not None) == valid, name
        out.append({"name": name, "note": note,
                    "outcome": "valid" if valid else "invalid",
                    "objectName": object_name, **(parts or {})})
    return out


def segment_name_parts(object_name):
    """What a segment's name says, or None if it isn't one."""
    match = re.fullmatch(
        r"ops/v1/([0-9a-f]{32})/([0-9]{20})-([0-9]{20})-([0-9a-f]{32})\.seg",
        object_name)
    if not match:
        return None
    first, last = int(match[3]), int(match[2])
    if not 0 < first <= last < 2**63:
        return None
    return {"device": match[1], "first": first, "last": last, "tagPrefix": match[4]}


def names_json():
    return {
        "contentTags": [
            {"kind": kind, "content": content.hex(), "tag": GRAPH.tag(kind, content).hex()}
            for kind, content in [
                (SEGMENT, SEGMENT_ONE), (SEGMENT, SEGMENT_TWO),
            ]
        ],
        "segmentNames": segment_names_json(),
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


# The characters with the Unicode property White_Space.
WHITE_SPACE = {*range(9, 14), 0x20, 0x85, 0xA0, 0x1680, *range(0x2000, 0x200B),
               0x2028, 0x2029, 0x202F, 0x205F, 0x3000}


def read_key_code(code):
    """The key of a code, or None if a reader refuses it."""
    text = "".join(c.lower() if c.isascii() else c for c in code
                   if c != "-" and ord(c) not in WHITE_SPACE)
    text = text.translate(str.maketrans("ilo", "110"))
    prefix, chars = text[:3], text[3:]
    if prefix != "gk1" or len(chars) != 55 or any(c not in ALPHABET for c in chars):
        return None
    bits = 0
    for c in chars:
        bits = bits << 5 | ALPHABET.index(c)
    data = (bits >> 3).to_bytes(34, "big")
    return data[:32] if bits % 8 == 0 and data[32:] == sha256(data[:32])[:2] else None


def replaced(code, index):
    """The code with one character replaced by the next in the alphabet."""
    index %= len(code)
    char = ALPHABET[ALPHABET.index(code[index]) + 1]
    return code[:index] + char + code[index + 1 :]


def key_codes_json():
    code = key_code(GRAPH.key)
    body = code[4:]
    assert "0" in body and "1" in body
    codes = {
        "key": GRAPH.key.hex(),
        "code": code,
        "accepted": [
            {"name": "upper-case", "code": code.upper()},
            {"name": "spaces", "code": code.replace("-", " - ")},
            {"name": "no-hyphens", "code": code.replace("-", "")},
            {"name": "o-and-i", "code": "gk1-" + body.replace("0", "o").replace("1", "i")},
            {"name": "o-and-l", "code": "gk1-" + body.replace("0", "O").replace("1", "l")},
            {"name": "prefix-gki", "code": "gki-" + body},
            {"name": "prefix-gkl", "code": "gkl-" + body},
            {"name": "prefix-gkl-upper-case", "code": "GKL-" + body},
            {"name": "tabs", "code": code.replace("-", "\t")},
            {"name": "line-breaks", "code": code.replace("-", "-\n") + "\n"},
            {"name": "line-breaks-of-two-characters", "code": code.replace("-", "-\r\n")},
            {"name": "carriage-returns", "code": code.replace("-", "\r")},
            {"name": "no-break-spaces", "code": code.replace("-", chr(0xA0))},
            {"name": "line-separators", "code": code.replace("-", chr(0x2028))},
            {"name": "next-lines", "code": code.replace("-", chr(0x85))},
            {"name": "hyphens-in-the-prefix", "code": "g-k-1" + body},
        ],
        "refused": [
            {"name": "wrong-key-character", "code": replaced(code, 4)},
            {"name": "wrong-check-character", "code": replaced(code, -2)},
            {"name": "spare-bits-not-zero", "code": replaced(code, -1)},
            {"name": "too-short", "code": code[:-1]},
            {"name": "too-long", "code": code + "0"},
            {"name": "letter-outside-alphabet", "code": code[:-1] + "u"},
            {"name": "underscores", "code": code.replace("-", "_")},
            {"name": "digit-not-ascii", "code": "gk1-" + body.replace("0", chr(0xFF10))},
            {"name": "kelvin-sign", "code": "g" + chr(0x212A) + "1-" + body},
            # Not White_Space, though some libraries count it as a space.
            {"name": "file-separators", "code": code.replace("-", chr(0x1C))},
            {"name": "prefix-missing", "code": body},
            {"name": "prefix-gk2", "code": "gk2-" + body},
            {"name": "prefix-gko", "code": "gko-" + body},
            {"name": "prefix-without-g", "code": code[1:]},
            {"name": "prefix-alone", "code": "gk1-"},
            {"name": "empty", "code": ""},
        ],
    }
    assert all(read_key_code(c["code"]) == GRAPH.key for c in codes["accepted"])
    assert all(read_key_code(c["code"]) is None for c in codes["refused"])
    return codes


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
        "statuses": statuses_json(),
        "directories": directories_json(),
        "keyCodes": key_codes_json(),
    }, sys.stdout, indent=1, ensure_ascii=False)
    print()


if __name__ == "__main__":
    main()
