#!/usr/bin/env -S uv run --script
# /// script
# requires-python = ">=3.9"
# dependencies = ["cryptography>=42"]
# ///
"""Gets a graph out of a copy of its bucket, without ge, Nodal or graph-syncd.

    read_bucket.py <copy of the bucket> <new folder>

It asks for the graph's key code. cli/docs/sqlite-graphs.md ("Getting a graph
out of its bucket without ge") says how to use it and what it writes. The exit
code is 0 only if nothing is missing, damaged, unknown or in conflict.

Correct this from the chapters in docs/storage-sync/ and never from the Swift
or Haskell code, since it is the evidence that the chapters suffice to read a
bucket.

Without the package cryptography (python3 read_bucket.py ...), the cipher below
does the same, at less than 1 MB a second.
"""

import datetime
import getpass
import hashlib
import hmac
import json
import os
import re
import string
import struct
import sys
import warnings

sys.path.insert(1, os.path.join(os.path.dirname(os.path.abspath(__file__)),
                                ".."))
from graph_log import (  # noqa: E402
    NULL, ORIGIN, Malformed, State, Wrong, classify, decode, head, item,
    named_by, raw_bytes, uint, wall)

try:
    from cryptography.exceptions import InvalidTag
    from cryptography.hazmat.primitives.ciphers.aead import ChaCha20Poly1305
except ImportError:
    ChaCha20Poly1305 = None

SEGMENT, BLOB, STATUS, DIRECTORY = 1, 2, 5, 6
HEADER, CHUNK, TAG = 53, 65536, 16
LARGEST_STATUS = 2 ** 20
LARGEST_SEGMENT = 2 ** 32
LARGEST_CHANGE = 2 ** 32 - 60
# Labels and system nodes: System nodes, System labels
PLAIN_LABELS, NAME = "zYrd5il95iVo", "wp5H8wIhlWDD"
SYSTEM_LABELS = {
    "mdW7mzTB3E8C": ".", NAME: "name", "qu1Rvx46g1Pn": "description",
    "OSUGVpQHVbat": "favorites", "1xBVwSoUx0oe": "worse",
    "4EaGEVNlNrqz": "merged-into", "SsuIal8QeBGq": "kind-of"}


class Unreadable(Exception):
    """An object of which nothing can be taken. step is the one of
    "Opening an envelope" that refuses it, or "invalid" or "newer-version" if
    it opens and its content is refused."""

    def __init__(self, step, why):
        super().__init__(why)
        self.step = step


# ChaCha20-Poly1305 (RFC 8439)

def block(key, counter, nonce):
    start = [0x61707865, 0x3320646e, 0x79622d32, 0x6b206574,
             *struct.unpack("<8L", key), counter, *struct.unpack("<3L", nonce)]
    x = list(start)

    def add(a, b, d, turn):
        x[a] = (x[a] + x[b]) & 0xffffffff
        v = x[d] ^ x[a]
        x[d] = (v << turn | v >> (32 - turn)) & 0xffffffff

    for _ in range(10):
        for a, b, c, d in ((0, 4, 8, 12), (1, 5, 9, 13), (2, 6, 10, 14),
                           (3, 7, 11, 15), (0, 5, 10, 15), (1, 6, 11, 12),
                           (2, 7, 8, 13), (3, 4, 9, 14)):
            add(a, b, d, 16)
            add(c, d, b, 12)
            add(a, b, d, 8)
            add(c, d, b, 7)
    return struct.pack("<16L", *((a + b) & 0xffffffff
                                 for a, b in zip(x, start)))


def encrypted(key, nonce, data):
    """Encrypts, and decrypts what is encrypted."""
    stream = b"".join(block(key, 1 + i, nonce)
                      for i in range((len(data) + 63) // 64))[:len(data)]
    both = int.from_bytes(data, "little") ^ int.from_bytes(stream, "little")
    return both.to_bytes(len(data), "little")


def tag_of(key, nonce, ciphertext, bound):
    once = block(key, 0, nonce)
    r = int.from_bytes(once[:16], "little")
    r &= 0x0ffffffc0ffffffc0ffffffc0fffffff
    data = b"".join((bound, bytes(-len(bound) % 16), ciphertext,
                     bytes(-len(ciphertext) % 16),
                     struct.pack("<2Q", len(bound), len(ciphertext))))
    total = 0
    for i in range(0, len(data), 16):
        total += int.from_bytes(data[i:i + 16] + b"\1", "little")
        total = total * r % (2 ** 130 - 5)
    total += int.from_bytes(once[16:32], "little")
    return (total % 2 ** 128).to_bytes(16, "little")


def open_chunk(key, nonce, sealed, bound):
    """None if the tag is wrong"""
    if ChaCha20Poly1305:
        try:
            return ChaCha20Poly1305(key).decrypt(nonce, sealed, bound)
        except InvalidTag:
            return None
    ciphertext, tag = sealed[:-TAG], sealed[-TAG:]
    if not hmac.compare_digest(tag_of(key, nonce, ciphertext, bound), tag):
        return None
    return encrypted(key, nonce, ciphertext)


# Encryption: keys, names and envelopes

def mac(key, data):
    return hmac.new(key, data, hashlib.sha256).digest()


class Keys:
    def __init__(self, graph_key, graph):
        def derived(use):
            # HKDF (RFC 5869) for at most 32 bytes
            info = b"io.github.lehmacdj.graph v1 " + use
            return mac(mac(graph, graph_key), info + b"\1")
        self.graph = graph
        self.id = derived(b"key id")[:16]
        self.encryption = derived(b"object encryption")
        self.names = derived(b"object names")

    def content_tag(self, kind, content):
        return mac(self.names, bytes([kind]) + content)

    def blob_name(self, digest):
        return "blobs/v1/" + mac(self.names, b"\2" + digest).hex()


def read_key_code(typed):
    """The 32 bytes of the key. Raises ValueError."""
    # isspace also takes U+001C to U+001F, which aren't White_Space.
    code = "".join(c for c in typed if c != "-" and (
        not c.isspace() or "\x1c" <= c <= "\x1f"))
    code = code.translate(str.maketrans(
        string.ascii_uppercase, string.ascii_lowercase)).translate(
            str.maketrans("ilo", "110"))
    digits = "0123456789abcdefghjkmnpqrstvwxyz"
    if not re.fullmatch("gk1[%s]{55}" % digits, code):
        raise ValueError("This isn't a key code. One is gk1 and 55 more "
                         "letters and digits.")
    bits = 0
    for c in code[3:]:
        bits = bits << 5 | digits.index(c)
    key = (bits >> 19).to_bytes(32, "big")
    if bits & 0x7ffff != int.from_bytes(
            hashlib.sha256(key).digest()[:2], "big") << 3:
        raise ValueError("The key code has a typing mistake.")
    return key


def padded(n):
    """Padmé"""
    e = n.bit_length() - 1
    step = 1 << e - e.bit_length()
    return -(-n // step) * step


def segment_place(name):
    """The device, first and last position and tag prefix in the name of a
    segment, or None"""
    found = re.fullmatch("ops/v1/([0-9a-f]{32})/([0-9]{20})-([0-9]{20})-"
                         "([0-9a-f]{32})[.]seg", name)
    if not found:
        return None
    last, first = int(found[2]), int(found[3])
    if not 0 < first <= last < 2 ** 63:
        return None
    return bytes.fromhex(found[1]), first, last, bytes.fromhex(found[4])


def kind_of(name):
    if segment_place(name):
        return SEGMENT
    if re.fullmatch("blobs/v1/[0-9a-f]{64}", name):
        return BLOB
    if re.fullmatch("devices/v1/[0-9a-f]{32}", name):
        return STATUS
    return DIRECTORY if name == "devices/v1/directory" else None


def opened(file, size, name, keys):
    """The content of an object in pieces, by steps 1 to 5 of "Opening an
    envelope". It can be trusted only once the last piece is there."""
    kind = kind_of(name)
    header = file.read(HEADER)
    if header[:3] != b"gso" or size < HEADER + 8 + TAG:
        raise Unreadable(1, "it is damaged, or no object of a graph")
    if kind in (STATUS, DIRECTORY) and size > LARGEST_STATUS:
        raise Unreadable(1, "it is larger than it can be")
    if header[3] != 1:
        raise Unreadable(2, "its envelope has the unknown version %d"
                         % header[3])
    if header[4] != kind:
        raise Unreadable(3, "it is an object of another kind than its name "
                         "says")
    if header[5:21] != keys.id:
        raise Unreadable(4, "it is sealed with another key (key id %s)"
                         % header[5:21].hex())
    damaged = Unreadable(5, "it is damaged, or under a wrong name")
    key = mac(keys.encryption, header[4:5] + header[21:])
    body = size - HEADER
    count = -(-body // (CHUNK + TAG))
    length = body - TAG * count
    left = None
    for i in range(count):
        last = i == count - 1
        sealed = file.read(CHUNK + TAG)
        if len(sealed) <= TAG or (last and file.read(1)):
            raise damaged
        piece = open_chunk(key, i.to_bytes(11, "big") + bytes([last]), sealed,
                           header + name.encode())
        if piece is None:
            raise damaged
        if i == 0:
            left = int.from_bytes(piece[:8], "big")
            if length != padded(left + 8):
                raise damaged
            piece = piece[8:]
        if piece[left:].strip(b"\0"):
            raise damaged
        yield piece[:left]
        left -= min(left, len(piece))


# Object storage and Devices and the directory: what is in the objects

def fields_of(content):
    """The array in a segment, a status or the directory, whose format version
    is looked at before anything else"""
    info = content[0] & 31 if content else 0
    size = 1 << info - 24 if 24 <= info < 28 else 0
    count = int.from_bytes(content[1:1 + size], "big") if size else info
    if count == 0 or content[:1 + size] != head(4, count):
        raise Wrong("it isn't an array")
    version = item(content, 1 + size, 2)[0]
    if type(version) is not int or version < 0:
        raise Wrong("it has no format version")
    if version != 1:
        raise Unreadable("newer-version", "a newer program wrote it (format "
                         "version %d)" % version)
    return decode(content)


def ids(v):
    if type(v) is not list or any(
            raw_bytes(a, 16) >= raw_bytes(b, 16) for a, b in zip(v, v[1:])):
        raise Wrong("its ids aren't a sorted list")
    return [raw_bytes(one, 16) for one in v]


def text(v):
    if type(v) is not str or "\0" in v:
        raise Wrong("not a text")
    return v


def same(found, wanted, what, step):
    if found != wanted:
        raise Unreadable(step, "it names another %s than its name" % what)


def segment(content, name, keys):
    """The bytes of its changes"""
    device, first, last, prefix = segment_place(name)
    if keys.content_tag(SEGMENT, content)[:16] != prefix:
        raise Unreadable(6, "its content doesn't fit its name")
    fields = fields_of(content)
    if len(fields) != 6 or type(fields[5]) is not list or \
            len(content) > LARGEST_SEGMENT:
        raise Wrong("it isn't a segment")
    same(raw_bytes(fields[1], 16), keys.graph, "graph", "invalid")
    same((raw_bytes(fields[2], 16), uint(fields[3]), uint(fields[4])),
         (device, first, last), "place", "invalid")
    return [raw_bytes(change) for change in fields[5]]


def status(content, name, keys):
    fields = fields_of(content)
    if len(fields) < 8:
        raise Wrong("it isn't a status")
    retired = None
    if fields[7] != NULL:
        if type(fields[7]) is not list or len(fields[7]) != 2:
            raise Wrong("not a retirement")
        retired = wall(fields[7][0]), raw_bytes(fields[7][1], 16)
    found = {"count": uint(fields[3]), "last_ids": ids(fields[4]),
             "name": text(fields[5]), "program": text(fields[6]),
             "retired": retired}
    same(raw_bytes(fields[1], 16), keys.graph, "graph", 6)
    same(raw_bytes(fields[2], 16).hex(), name[11:], "device", 6)
    return found


def directory(content, name, keys):
    """The ids of the devices"""
    fields = fields_of(content)
    if len(fields) < 3:
        raise Wrong("it isn't a directory")
    found = ids(fields[2])
    same(raw_bytes(fields[1], 16), keys.graph, "graph", 6)
    return found


def read_object(file, size, name, keys):
    """What a segment, a status or the directory holds"""
    content = b"".join(opened(file, size, name, keys))
    read = {SEGMENT: segment, STATUS: status, DIRECTORY: directory}
    try:
        return read[kind_of(name)](content, name, keys)
    except (Malformed, Wrong) as error:
        raise Unreadable("invalid", "its content breaks a rule of the format "
                         "(%s)" % error)


# Merge semantics

class Graph:
    """What these valid changes, by their ids, amount to"""

    def __init__(self, changes):
        self.changes, self.state = changes, State()
        # Every version that ever was, by its tag: node, hash, size, content
        self.versions = {}
        for name, change in changes.items():
            self.state.apply(name, change)
            for index, action in enumerate(change.actions):
                if action[0] == 5:
                    self.versions[name, index] = action[1], *action[2]
        self.edges = set(self.state.edges.values())
        self.nodes = {ORIGIN, *self.state.nodes.values()}.union(
            *self.edges, (v[0] for v in self.state.data.values() if v[1]))
        self.current, self.earlier = {}, {}
        for tag in sorted(self.versions, key=self.order):
            there = self.current if tag in self.state.data else self.earlier
            there.setdefault(self.versions[tag][0], []).append(tag)

    def order(self, tag):
        return self.changes[tag[0]].stamp, tag

    def contents(self, node):
        """The distinct hashes of its current versions, None for a deletion.
        More than one is a conflict."""
        return list(dict.fromkeys(
            self.versions[tag][1] for tag in self.current.get(node, ())))


# From the copy to the new folder

class Bucket:
    """Reads everything in the folder of a graph, and writes the contents of
    its nodes. problems has whatever isn't as it should be."""

    def __init__(self, folder, keys, data):
        self.folder, self.keys, self.data = folder, keys, data
        self.problems, self.ignored, self.held = [], 0, set()
        self.changes, self.statuses, self.logs = {}, {}, {}
        self.devices = None
        blobs = []
        for name in objects(folder):
            kind = kind_of(name)
            if name.startswith(("merged/", "snapshots/")):
                self.ignored += 1
            elif kind is None:
                self.problem("%r wasn't read: version 1 of the format has no "
                             "such object. A newer program may have written "
                             "it.", name)
            elif kind == BLOB:
                blobs.append(name)
            else:
                if kind == SEGMENT:
                    device, *place, _ = segment_place(name)
                    self.logs.setdefault(device, []).append(place)
                self.read(name, self.take)
        self.graph = Graph({name: change for name, (verdict, change)
                            in self.changes.items() if verdict == "valid"})
        self.look_for_missing_changes()
        self.write_contents(blobs)

    def problem(self, words, *values):
        self.problems.append(words % values)

    def read(self, name, take):
        path = os.path.join(self.folder, name)
        try:
            # Anything else, such as a pipe, could block.
            if not os.path.isfile(path):
                raise OSError("it isn't a file")
            with open(path, "rb") as file:
                take(name, file, os.path.getsize(path))
        except (Unreadable, OSError) as error:
            lost = "" if kind_of(name) != SEGMENT else \
                " The changes in it are missing."
            self.problem("%s can't be read: %s.%s", name, error, lost)

    def take(self, name, file, size):
        found = read_object(file, size, name, self.keys)
        kind = kind_of(name)
        if kind == STATUS:
            self.statuses[bytes.fromhex(name[11:])] = found
        elif kind == DIRECTORY:
            self.devices = found
        else:
            for data in found:
                self.take_change(name, data)

    def take_change(self, place, data):
        verdict, name, change = classify(data)
        if name is None or len(data) > LARGEST_CHANGE:
            self.problem("%s has a change that is damaged and can't be used.",
                         place)
        elif name not in self.changes:
            self.changes[name] = verdict, change
            if verdict != "valid":
                self.problem(
                    "The change %s was left out, since %s (in %s).",
                    name.hex(), "it breaks a rule of the format"
                    if verdict == "invalid" else
                    "only a newer program can understand it", place)

    def look_for_missing_changes(self):
        if self.devices is None:
            self.problem("The list of devices (devices/v1/directory) is "
                         "missing. It has nothing of the graph itself.")
        for device in sorted({*self.logs, *self.statuses,
                              *(self.devices or ())}):
            reached = 0
            for first, last in sorted(self.logs.get(device, ())):
                if first > reached + 1:
                    self.problem("Changes are missing: the device %s sent "
                                 "positions %d to %d, which aren't here.",
                                 device.hex(), reached + 1, first - 1)
                reached = max(reached, last)
            if device not in self.statuses:
                self.problem("The status of the device %s is missing, so "
                             "nothing tells whether its last changes are "
                             "here.", device.hex())
            elif self.statuses[device]["count"] > reached:
                self.problem("Changes are missing: the device %s sent "
                             "positions %d to %d, which aren't here.",
                             device.hex(), reached + 1,
                             self.statuses[device]["count"])
        named = {}
        for name, change in self.graph.changes.items():
            for other in {change.previous, *named_by(change)} - {None}:
                named.setdefault(other, "the change " + name.hex())
        for device, found in self.statuses.items():
            for other in found["last_ids"]:
                named.setdefault(other, "the status of " + device.hex())
        for name in sorted(named.keys() - self.changes.keys()):
            self.problem("The change %s is missing, or was never sent. %s "
                         "names it.", name.hex(), named[name])

    def write_contents(self, blobs):
        wanted = {}
        for tag, (node, digest, size, inline) in self.graph.versions.items():
            if inline is not None and digest not in self.held:
                with open(os.path.join(self.data, digest.hex()), "wb") as out:
                    out.write(inline)
                self.held.add(digest)
            if digest:
                wanted.setdefault(digest, []).append((tag, node, size))
        for name in blobs:
            self.read(name, self.take_blob)
        for digest in sorted(self.held - wanted.keys()):
            self.problem("data/%s is no node's data here. The change that "
                         "uses it may be missing.", digest.hex())
        for digest in sorted(wanted.keys() - self.held):
            uses = wanted[digest]
            now = sorted({node for tag, node, _ in uses
                          if tag in self.graph.state.data})
            self.problem(
                "A file of %d bytes is missing: %s of %s. It is %s in the "
                "bucket, and its content has the hash %s.", uses[0][2],
                "the data" if now else "an earlier version of the data",
                ", ".join(now or sorted({node for _, node, _ in uses})),
                self.keys.blob_name(digest), digest.hex())

    def take_blob(self, name, file, size):
        part, hashed = os.path.join(self.data, "unfinished"), hashlib.sha256()
        try:
            with open(part, "wb") as out:
                for piece in opened(file, size, name, self.keys):
                    hashed.update(piece)
                    out.write(piece)
            if self.keys.blob_name(hashed.digest()) != name:
                raise Unreadable(6, "its content doesn't fit its name")
            os.replace(part, os.path.join(self.data, hashed.hexdigest()))
            self.held.add(hashed.digest())
        finally:
            if os.path.exists(part):
                os.remove(part)


def fail(error):
    raise error


def objects(folder):
    """The names of the objects in the folder of a graph"""
    for base, folders, files in os.walk(folder, onerror=fail):
        folders.sort()
        # A link to a folder isn't followed, so it has to be named.
        links = [f for f in folders if os.path.islink(os.path.join(base, f))]
        for one in sorted(files + links):
            # The Finder makes these in every folder that somebody opens.
            if one != ".DS_Store":
                path = os.path.relpath(os.path.join(base, one), folder)
                yield path.replace(os.sep, "/")


def graphs_in(folder):
    return [base for base, folders, _ in os.walk(folder, onerror=fail)
            if re.fullmatch("[0-9a-f]{32}", os.path.basename(base))
            and {"ops", "blobs", "devices"} & set(folders)]


def has_key(folder, keys):
    """Whether any object is sealed with this key"""
    for name in filter(kind_of, objects(folder)):
        path = os.path.join(folder, name)
        if os.path.isfile(path) and os.access(path, os.R_OK):
            with open(path, "rb") as file:
                if file.read(HEADER)[5:21] == keys.id:
                    return True
    return False


def date(milliseconds):
    try:
        return (datetime.datetime(1970, 1, 1) + datetime.timedelta(
            milliseconds=milliseconds)).isoformat("T", "milliseconds") + "Z"
    except OverflowError:
        return "%d ms after 1970" % milliseconds


def export(bucket, out):
    """Writes all but the contents, which are there. Returns the report."""
    graph, statuses = bucket.graph, bucket.statuses

    def content_text(digest, limit):
        path = os.path.join(bucket.data, digest.hex()) if digest else ""
        if digest not in bucket.held or os.path.getsize(path) > limit:
            return None
        with open(path, "rb") as file:
            try:
                return file.read().decode()
            except UnicodeDecodeError:
                return None

    def version(tag):
        _, digest, size, _ = graph.versions[tag]
        change = graph.changes[tag[0]]
        found = {"written": date(change.stamp[0]),
                 "device": change.device.hex(), "deleted": digest is None}
        if digest:
            found.update(size=size, sha256=digest.hex(), file="data/" +
                         digest.hex() if digest in bucket.held else None)
            short = content_text(digest, 1024)
            if short is not None:
                found["text"] = short
        return found

    def node(name):
        created, modified = graph.state.times.get(name, (None, None))
        return {"created": created and date(created[0]),
                "modified": modified and date(modified[0]),
                "conflict": len(graph.contents(name)) > 1,
                "data": list(map(version, graph.current.get(name, ()))),
                "earlier": list(map(version, graph.earlier.get(name, ())))}

    def texts(name):
        found = (content_text(d, 2 ** 16) for d in graph.contents(name))
        return [one for one in found if one is not None]

    names = {}
    for source, label, sink in graph.edges:
        if label == NAME:
            names.setdefault(source, []).extend(texts(sink))

    def label_text(label):
        if label in SYSTEM_LABELS:
            return SYSTEM_LABELS[label]
        if (PLAIN_LABELS, label, label) in graph.edges:
            return " | ".join(texts(label))
        return min(names.get(label, [""]))

    def save(name, value):
        with open(os.path.join(out, name), "w", encoding="utf-8") as file:
            json.dump(value, file, ensure_ascii=False, indent=1)
            file.write("\n")

    save("nodes.json", {name: node(name) for name in sorted(graph.nodes)})
    save("deleted-nodes.json", {name: node(name) for name in sorted(
        {v[0] for v in graph.versions.values()} - graph.nodes)})
    written = [change.device for change in graph.changes.values()]
    save("devices.json", {device.hex(): {
        "name": statuses[device]["name"] if device in statuses else None,
        "retired": date(statuses[device]["retired"][0])
        if device in statuses and statuses[device]["retired"] else None,
        "changes": written.count(device)}
        for device in sorted({*statuses, *written})})
    labels = {label: label_text(label) for _, label, _ in graph.edges}
    with open(os.path.join(out, "edges.tsv"), "w", encoding="utf-8") as file:
        file.write("source\tlabel\tsink\ttext of the label\n")
        for edge in sorted(graph.edges):
            # As in JSON, so that a tab or a new line in a text is no other
            # column or row
            file.write("\t".join(edge) + "\t" + json.dumps(
                labels[edge[1]], ensure_ascii=False)[1:-1] + "\n")

    for name in sorted(graph.nodes):
        if len(graph.contents(name)) > 1:
            bucket.problem("The data of %s is in conflict. nodes.json has all "
                           "%d versions.", name, len(graph.current[name]))
    lines = ["The graph %s has %d nodes and %d edges, from %d changes."
             % (bucket.keys.graph.hex(), len(graph.nodes), len(graph.edges),
                len(graph.changes))]
    if bucket.ignored:
        lines.append("%d objects in merged/ and snapshots/ weren't read. They "
                     "only repeat what others have." % bucket.ignored)
    nameless = len(set(written) - statuses.keys())
    if nameless:
        lines.append("%d device ids that wrote changes have no name here. A "
                     "device writes under another id until it syncs. If the "
                     "graph was moved, the old bucket has the names of devices "
                     "that were retired before." % nameless)
    lines.append("Problems: %d" % len(bucket.problems) if bucket.problems
                 else "Nothing is missing, damaged or in conflict.")
    return lines + ["- " + one for one in bucket.problems]


def main(arguments):
    if len(arguments) != 2 or arguments[0].startswith("-"):
        sys.exit("Usage: read_bucket.py <copy of the bucket> <new folder>")
    copy, out = map(os.path.realpath, arguments)
    if os.path.commonpath([copy, out]) == copy:
        sys.exit("The new folder can't be inside the copy of the bucket.")
    if os.path.lexists(out) and not (os.path.isdir(out)
                                     and not os.listdir(out)):
        sys.exit("%s is there already, and isn't an empty folder." % out)
    found = graphs_in(copy)
    if len(found) != 1:
        sys.exit("Name the folder of one graph. Its name is the graph's id, "
                 "which the key needs, and it has the folders ops, blobs and "
                 "devices. " + ("These are here:\n" + "\n".join(found)
                                if found else "None is in %s." % copy))
    # Without a terminal, getpass could ask at another one or show the code.
    warnings.simplefilter("error", getpass.GetPassWarning)
    typed = getpass.getpass("Key code of the graph (it isn't shown): ") \
        if sys.stdin.isatty() else sys.stdin.readline()
    try:
        key = read_key_code(typed)
    except ValueError as error:
        sys.exit(str(error))
    keys = Keys(key, bytes.fromhex(os.path.basename(found[0])))
    if not has_key(found[0], keys):
        sys.exit("This is the key of another graph: no object here is sealed "
                 "with it.")
    if not ChaCha20Poly1305:
        print("The package cryptography isn't here, so this is slow.",
              file=sys.stderr)
    data = os.path.join(out, "data")
    os.makedirs(data)
    bucket = Bucket(found[0], keys, data)
    report = "\n".join(export(bucket, out)) + "\n"
    with open(os.path.join(out, "report.txt"), "w", encoding="utf-8") as file:
        file.write(report)
    print(report, end="")
    return 1 if bucket.problems else 0


if __name__ == "__main__":
    sys.exit(main(sys.argv[1:]))
