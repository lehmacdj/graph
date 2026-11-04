#!/usr/bin/env python3
"""What the text data of a node-file graph is: who links to it, by which
label, and whether it is a URL. Read only.
Usage: python3 -I text-nodes.py <graph-dir>
"""
import collections
import json
import os
import re
import subprocess
import sys

graph = sys.argv[1]
names = os.listdir(graph)
data_ids = sorted(n[:-5] for n in names if n.endswith(".data"))
incoming = collections.defaultdict(list)
for n in names:
    if n.endswith(".json"):
        with open(os.path.join(graph, n), "rb") as f:
            node = json.load(f)
        for e in node.get("outgoing", []):
            incoming[e["n"]].append((node["id"], e["t"]))
mime = {}
for k in range(0, len(data_ids), 500):
    batch = data_ids[k:k + 500]
    p = subprocess.run(["file", "--brief", "--mime-type"]
                       + [os.path.join(graph, i + ".data") for i in batch],
                       capture_output=True, text=True, check=True)
    mime.update(zip(batch, (l.strip() for l in p.stdout.splitlines())))
text = [i for i, m in mime.items() if m.startswith("text/")]
labels = collections.Counter()
url_like = 0
for i in text:
    with open(os.path.join(graph, i + ".data"), "rb") as f:
        head = f.read(200)
    if re.match(rb"\s*https?://\S+\s*$", head):
        url_like += 1
    for src, label in incoming.get(i, []):
        if src not in ("VEfLhuTgZ88Z",):
            labels[label if len(label) < 20 else "<long label>"] += 1
print("text nodes", len(text), "whole content a URL", url_like)
print("labels into text nodes", labels.most_common(15))
# json nodes: who links to them
js = [i for i, m in mime.items() if m == "application/json"]
print("json incoming", collections.Counter(
    l if len(l) < 30 else l[:30] for i in js for s, l in incoming[i]).most_common(5))
