#!/usr/bin/env python3
"""Generate a graph of node files with about the given number of edges.

usage: generate-node-files.py <new directory> <edges>
         [--nodes N] [--label-bytes N] [--files N] [--file-bytes N]

For load tests of importing and syncing: a
spanning tree from the origin plus random edges, half as many nodes as
edges (or --nodes), and data on every 100th node. Labels are padded to --label-bytes
(default: short labels) to make operations larger without more edges.
--files makes N more nodes as an import of a URL leaves them: with data of
about --file-bytes (default 40000), half of it images by their first bytes,
and with edges from the tree of dates, the file hashes, the imported URLs
(of 325 domains) and a node of the graph. For a graph of the owner's size:
110000 --nodes 6500 --files 22000.
Deterministic (seeded), so runs are comparable.
"""

import hashlib
import json
import os
import random
import sys

BASE62 = "0123456789ABCDEFGHIJKLMNOPQRSTUVWXYZabcdefghijklmnopqrstuvwxyz"
ORIGIN = "000000000000"
IMPORT_DATES = "S00KkOYoVpFu"
FILE_HASHES = "AhQufiPzgyRf"
IMPORT_URLS = "a0fVkm0kR7KE"


def main():
    args = sys.argv[1:]

    def option(name, default):
        if name not in args:
            return default
        i = args.index(name)
        value = int(args[i + 1])
        del args[i : i + 2]
        return value

    node_count = option("--nodes", 0)
    label_bytes = option("--label-bytes", 0)
    file_count = option("--files", 0)
    file_bytes = option("--file-bytes", 40000)
    if len(args) != 2:
        sys.exit(__doc__)
    directory, edge_count = args[0], int(args[1])
    rng = random.Random(1)
    nids = [ORIGIN]
    seen = {ORIGIN}

    def new_node():
        while True:
            nid = "".join(rng.choice(BASE62) for _ in range(12))
            if nid not in seen:
                seen.add(nid)
                return nid

    while len(nids) < max(2, node_count or edge_count // 2):
        nids.append(new_node())

    def label(k):
        text = f"l{k}"
        return text + "-" * max(0, label_bytes - len(text))

    edges = set()
    for i in range(1, len(nids)):
        edges.add((nids[rng.randrange(i)], label(i % 97), nids[i]))
    while len(edges) < edge_count:
        edges.add((rng.choice(nids), label(rng.randrange(97)), rng.choice(nids)))

    os.makedirs(directory)
    parents = len(nids)
    dates = {}
    for i in range(file_count):
        nid = new_node()
        start = rng.choice([b"\x89PNG\r\n\x1a\n", b"\xff\xd8\xff\xe0", b"text ", b"\0"])
        data = start + rng.randbytes(rng.randrange(2 * file_bytes))
        with open(os.path.join(directory, nid + ".data"), "wb") as f:
            f.write(data)
        date = IMPORT_DATES
        path = f"{2015 + i % 10}", f"{i % 12 + 1:02}", f"{i % 28 + 1:02}"
        for depth, part in enumerate(path, 1):
            if path[:depth] not in dates:
                dates[path[:depth]] = new_node()
                edges.add((date, part, dates[path[:depth]]))
            date = dates[path[:depth]]
        time = f"{i % 24:02}:{i % 60:02}:{i % 59:02}.{i:012}"
        edges.add((date, time, nid))
        edges.add((FILE_HASHES, hashlib.sha512(data).hexdigest(), nid))
        edges.add((IMPORT_URLS, f"https://site{i % 325}.example/files/{i}.bin", nid))
        edges.add((nids[rng.randrange(parents)], label(i % 97), nid))
        nids.append(nid)
    if file_count:
        nids += [IMPORT_DATES, FILE_HASHES, IMPORT_URLS, *dates.values()]

    outgoing = {n: [] for n in nids}
    incoming = {n: [] for n in nids}
    for s, l, o in sorted(edges):
        outgoing[s].append({"t": l, "n": o})
        incoming[o].append({"t": l, "n": s})
    for i, n in enumerate(nids):
        node = {"id": n, "incoming": incoming[n], "outgoing": outgoing[n]}
        with open(os.path.join(directory, n + ".json"), "w") as f:
            json.dump(node, f, separators=(",", ":"))
        if i % 100 == 0 and i < parents:
            with open(os.path.join(directory, n + ".data"), "w") as f:
                f.write(f"data of node {i} ({n})\n")
    print(f"{len(nids)} nodes, {len(edges)} edges in {directory}")


main()
