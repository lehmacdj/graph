import json, os, sys, collections
d = sys.argv[1]
out = {}
data = {}
for f in os.listdir(d):
    if f.endswith('.json'):
        try:
            j = json.load(open(os.path.join(d, f)))
        except Exception as e:
            continue
        out[j['id']] = j.get('outgoing', [])
    elif f.endswith('.data'):
        data[f[:-5]] = os.path.getsize(os.path.join(d, f))
edges = set()
for s, os_ in out.items():
    for e in os_:
        edges.add((s, e['t'], e['n']))
# date tree
root = 'S00KkOYoVpFu'
dt = set()
level = {root}
for depth in range(4):
    nxt = set()
    for s in level:
        for e in out.get(s, []):
            dt.add((s, e['t'], e['n']))
            if depth < 3: nxt.add(e['n'])
    level = nxt
rest = edges - dt
labels_all = collections.Counter(l for _, l, _ in edges)
labels_rest = collections.Counter(l for _, l, _ in rest)
dt_nodes = {s for s, _, _ in dt if s != root} | {o for _, _, o in dt if any(o == s for s in out) and False}
print('nodes', len(out), 'edges', len(edges), 'datetree edges', len(dt), 'rest', len(rest))
print('distinct labels all', len(labels_all), 'rest', len(labels_rest))
tb = sum(len(l.encode()) for l in labels_rest)
print('bytes of distinct rest label texts', tb, 'avg', tb/len(labels_rest))
print('data files', len(data), 'small<=1KiB', sum(1 for v in data.values() if v <= 1024), 'bytes small', sum(v for v in data.values() if v <= 1024), 'total data bytes', sum(data.values()))
# date-tree internal nodes (years/months/days)
internal = set()
level = {root}
for depth in range(3):
    nxt = set()
    for s in level:
        for e in out.get(s, []): nxt.add(e['n'])
    internal |= nxt; level = nxt
print('date tree internal nodes', len(internal))
# dated nodes: sinks of leaf edges
leaf_targets = collections.Counter()
for s in level:
    for e in out.get(s, []): leaf_targets[e['n']] += 1
print('dated nodes', len(leaf_targets), 'instants', sum(leaf_targets.values()))
# sample path
s = root
for i in range(5):
    o = out.get(s, [])
    print(i, s, len(o), o[:3])
    if not o: break
    s = o[0]['n']
# labels from fh / urls
for sysn, name in [('AhQufiPzgyRf','file-hashes'),('a0fVkm0kR7KE','import-urls'),('pbYxBO6fzBQV','tags')]:
    print(name, len(out.get(sysn, [])))
# time-like labels anywhere
import re
tl = re.compile(r'^\d\d:\d\d:\d\d')
print('time-labelled edges anywhere', sum(1 for _, l, _ in edges if tl.match(l)))
print('time-labelled edges not in dt', sum(1 for e in rest if tl.match(e[1])))
