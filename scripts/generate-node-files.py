#!/usr/bin/env python3
"""Generate a graph of node files with about the given number of edges.

usage: generate-node-files.py <new directory> <edges> [--label-bytes N]

For load tests of importing and syncing (scripts/sync-e2e.sh --large): a
spanning tree from the origin plus random edges, half as many nodes as
edges, and data on every 100th node. Labels are padded to --label-bytes
(default: short labels) to make operations larger without more edges.
Deterministic (seeded), so runs are comparable.
"""

import json
import os
import random
import sys

BASE62 = "0123456789ABCDEFGHIJKLMNOPQRSTUVWXYZabcdefghijklmnopqrstuvwxyz"
ORIGIN = "000000000000"


def main():
    args = sys.argv[1:]
    label_bytes = 0
    if "--label-bytes" in args:
        i = args.index("--label-bytes")
        label_bytes = int(args[i + 1])
        del args[i : i + 2]
    if len(args) != 2:
        sys.exit(__doc__)
    directory, edge_count = args[0], int(args[1])
    rng = random.Random(1)
    nids = [ORIGIN]
    seen = {ORIGIN}
    while len(nids) < max(2, edge_count // 2):
        nid = "".join(rng.choice(BASE62) for _ in range(12))
        if nid not in seen:
            seen.add(nid)
            nids.append(nid)

    def label(k):
        text = f"l{k}"
        return text + "-" * max(0, label_bytes - len(text))

    edges = set()
    for i in range(1, len(nids)):
        edges.add((nids[rng.randrange(i)], label(i % 97), nids[i]))
    while len(edges) < edge_count:
        edges.add((rng.choice(nids), label(rng.randrange(97)), rng.choice(nids)))

    outgoing = {n: [] for n in nids}
    incoming = {n: [] for n in nids}
    for s, l, o in sorted(edges):
        outgoing[s].append({"t": l, "n": o})
        incoming[o].append({"t": l, "n": s})
    os.makedirs(directory)
    for i, n in enumerate(nids):
        node = {"id": n, "incoming": incoming[n], "outgoing": outgoing[n]}
        with open(os.path.join(directory, n + ".json"), "w") as f:
            json.dump(node, f, separators=(",", ":"))
        if i % 100 == 0:
            with open(os.path.join(directory, n + ".data"), "w") as f:
                f.write(f"data of node {i} ({n})\n")
    print(f"{len(nids)} nodes, {len(edges)} edges in {directory}")


main()
