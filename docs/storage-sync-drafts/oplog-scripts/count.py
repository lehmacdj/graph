import json, os, sys, collections
d = sys.argv[1]
IMPORT_DATES = "S00KkOYoVpFu"
nodes = {}
for name in os.listdir(d):
    if not name.endswith(".json"): continue
    with open(os.path.join(d, name), "rb") as f:
        try: j = json.load(f)
        except Exception as e: print("bad", name, e); continue
    nodes[j["id"]] = j
# date tree: everything reachable from import-dates via outgoing edges
tree = set()
stack = [IMPORT_DATES]
while stack:
    n = stack.pop()
    if n in tree or n not in nodes: continue
    tree.add(n)
    for e in nodes[n].get("outgoing", []): stack.append(e["n"])
edges = set()
for n, j in nodes.items():
    for e in j.get("outgoing", []): edges.add((n, e["t"], e["n"]))
    for e in j.get("incoming", []): edges.add((e["n"], e["t"], n))
tree_edges = {e for e in edges if e[0] in tree or e[2] in tree}
rest = edges - tree_edges
labels_all = {e[1] for e in edges}
labels_rest = {e[1] for e in rest}
label_bytes = sum(len(l.encode()) for l in labels_rest)
print("nodes", len(nodes), "date-tree nodes", len(tree))
print("edges", len(edges), "date-tree edges", len(tree_edges), "other", len(rest))
print("distinct labels all", len(labels_all), "non-date-tree", len(labels_rest), "label bytes", label_bytes)
# how many nodes are only in the tree
only_tree = [n for n in tree if n != IMPORT_DATES]
print("nodes with data", sum(1 for n in nodes if os.path.exists(os.path.join(d, n + ".data"))))
sizes = []
for n in nodes:
    p = os.path.join(d, n + ".data")
    if os.path.exists(p): sizes.append(os.path.getsize(p))
sizes.sort()
print("data files", len(sizes), "<=1KiB", sum(1 for s in sizes if s <= 1024), "<=4KiB", sum(1 for s in sizes if s <= 4096), "total GB", sum(sizes)/1e9)
print("inline bytes (<=1KiB)", sum(s for s in sizes if s <= 1024))
# per-node outgoing counts for non-tree nodes
deg = collections.Counter()
for e in rest: deg[e[0]] += 1
print("largest out-degree non-tree", deg.most_common(5))
