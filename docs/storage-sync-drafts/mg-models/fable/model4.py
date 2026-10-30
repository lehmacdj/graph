"""Model of candidate 4 (merge {node, into, seen}) with receivers moving
covered rows and chasing placements through later merges.

Coverage rule (refined): a merge m covers row r iff tag(r) <= m.seen and
(r.placed_by is None or r.placed_by <= m.seen).  Fan-out tie-break: the
covering merge with the smallest tag.  merged-into rows are not moved by
their source position.

Checks: for random histories, apply all ops to fresh replicas in random
orders (per-device seq order kept) and compare the visible triples.
Reports divergence separately for histories with and without a concurrent
fan-out (two concurrent merges of one node).
"""
import random, sys, itertools
MI = "MI"

def le(tag, seen):
    d, s = tag[0], tag[1]
    return seen.get(d, 0) >= s

class Replica:
    def __init__(self):
        self.rows = {}      # tag -> [s, l, o, placed_by]
        self.tomb = set()
        self.merges = []    # (tag, node, into, seen)
        self.vv = {}
    def covers(self, m, tag, placed_by):
        return le(tag, m[3]) and (placed_by is None or le(placed_by, m[3]))
    def chase(self, t):
        while True:
            row = self.rows.get(t)
            if row is None: return
            best = None
            for m in self.merges:
                node = m[1]
                touches = (row[0] == node and row[1] != MI) or row[1] == node or row[2] == node
                if touches and self.covers(m, t, row[3]):
                    if best is None or m[0] < best[0]: best = m
            if best is None: return
            node, into = best[1], best[2]
            if row[1] != MI and row[0] == node: row[0] = into
            if row[1] == node: row[1] = into
            if row[2] == node: row[2] = into
            row[3] = best[0]
    def apply(self, op):
        kind = op[0]
        if kind == "add":
            _, t, s, l, o = op
            if t in self.tomb or t in self.rows: return
            self.rows[t] = [s, l, o, None]
            self.chase(t)
        elif kind == "rm":
            for t in op[1]:
                self.rows.pop(t, None); self.tomb.add(t)
        elif kind == "merge":
            _, t, node, into, seen = op
            self.merges.append((t, node, into, seen))
            if t not in self.tomb and t not in self.rows:
                self.rows[t] = [node, MI, into, None]
            for rt in list(self.rows):
                self.chase(rt)
    def triples(self):
        return frozenset((r[0], r[1], r[2]) for r in self.rows.values())

def gen(seed, ndev=3, steps=14, nodes=("a","b","c","d")):
    rng = random.Random(seed)
    devs = list(range(ndev))
    seq = {d: 0 for d in devs}
    applied = {d: set() for d in devs}      # op tags applied per device
    vv = {d: {} for d in devs}
    ops = []                                 # in global write order
    byid = {}
    for _ in range(steps):
        d = rng.choice(devs)
        # sync: apply some other devices' ops in seq order
        for e in devs:
            if e == d: continue
            pending = [op for op in ops if op[1][0] == e and op[1] not in applied[d]]
            k = rng.randint(0, len(pending))
            for op in pending[:k]:
                applied[d].add(op[1]); vv[d][e] = op[1][1]
        # local view
        rep = Replica()
        for op in ops:
            if op[1] in applied[d]: rep.apply(op)
        seq[d] += 1
        t = (d, seq[d])
        r = rng.random()
        if r < 0.45:
            op = ("add", t, rng.choice(nodes), "l%d" % rng.randint(0,2), rng.choice(nodes))
        elif r < 0.6 and rep.rows:
            ts = [x for x in rep.rows if rep.rows[x][1] != MI]
            if not ts: continue
            op = ("rm", tuple(sorted(rng.sample(ts, min(len(ts), rng.randint(1,2))))))
            op = ("rm", op[1], t)
        else:
            a, b = rng.sample(nodes, 2)
            op = ("merge", t, a, b, dict(vv[d]))
        ops.append(op); byid[t] = op
        applied[d].add(t); vv[d][d] = seq[d]
    return ops

def optag(op):
    return op[2] if op[0] == "rm" else op[1]

def concurrent_fanout(ops):
    ms = [op for op in ops if op[0] == "merge"]
    for m1, m2 in itertools.combinations(ms, 2):
        if m1[2] == m2[2] and not le(m1[1], m2[4]) and not le(m2[1], m1[4]):
            return True
    return False

def run(trials, orders):
    stats = {True: [0,0], False: [0,0]}
    example = None
    for seed in range(trials):
        ops = gen(seed)
        if not ops: continue
        fo = concurrent_fanout(ops)
        results = set()
        for k in range(orders):
            rng = random.Random(seed * 1000 + k)
            perdev = {}
            for op in ops: perdev.setdefault(optag(op)[0], []).append(op)
            order = []
            queues = {d: list(v) for d, v in perdev.items()}
            while any(queues.values()):
                d = rng.choice([d for d in queues if queues[d]])
                order.append(queues[d].pop(0))
            rep = Replica()
            for op in order: rep.apply(op)
            results.add(rep.triples())
        stats[fo][0] += 1
        if len(results) > 1:
            stats[fo][1] += 1
            if fo and example is None: example = (seed, results)
    for fo in (False, True):
        n, bad = stats[fo]
        print("fan-out=%s: %d histories, %d diverged" % (fo, n, bad))
    if example:
        print("example divergence (seed %d), %d distinct final states" % (example[0], len(example[1])))

if __name__ == "__main__":
    run(int(sys.argv[1]) if len(sys.argv) > 1 else 1500, 6)
