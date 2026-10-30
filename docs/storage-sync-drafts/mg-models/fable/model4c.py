"""Candidate 4 with causal delivery: a merge is applied only once the local
version vector covers its `seen`; later operations of its device wait behind
it.  Rows carry placed_by; merges are NOT kept after they apply (no chase
afterwards).  Coverage: tag <= seen and placed_by <= seen (or raw).
merged-into rows are not moved by source position.
Variants: --keep-merges keeps records and chases later placements too.
"""
import random, sys, itertools
MI = "MI"

def le(tag, seen):
    return seen.get(tag[0], 0) >= tag[1]

def optag(op):
    return op[2] if op[0] == "rm" else op[1]

class Replica:
    def __init__(self, keep=False):
        self.rows = {}; self.tomb = set(); self.vv = {}
        self.merges = []; self.keep = keep
        self.waiting = {}   # device -> list of ops waiting (head not applicable)
    def covers(self, m, tag, placed_by):
        return le(tag, m[3]) and (placed_by is None or le(placed_by, m[3]))
    def move(self, t, m):
        row = self.rows[t]; node, into = m[1], m[2]
        touches = (row[0] == node and row[1] != MI) or row[1] == node or row[2] == node
        if not touches or not self.covers(m, t, row[3]): return False
        if row[1] != MI and row[0] == node: row[0] = into
        if row[1] == node: row[1] = into
        if row[2] == node: row[2] = into
        row[3] = m[0]; return True
    def chase(self, t):
        if not self.keep: return
        while t in self.rows:
            cands = [m for m in self.merges if self.move_test(t, m)]
            if not cands: return
            self.move(t, min(cands))
    def move_test(self, t, m):
        row = self.rows[t]; node = m[1]
        touches = (row[0] == node and row[1] != MI) or row[1] == node or row[2] == node
        return touches and self.covers(m, t, row[3])
    def do(self, op):
        kind = op[0]
        if kind == "add":
            _, t, s, l, o = op
            if t not in self.tomb and t not in self.rows:
                self.rows[t] = [s, l, o, None]; self.chase(t)
        elif kind == "rm":
            for t in op[1]:
                self.rows.pop(t, None); self.tomb.add(t)
        else:
            _, t, node, into, seen = op
            m = (t, node, into, seen)
            if self.keep: self.merges.append(m)
            if t not in self.tomb and t not in self.rows:
                self.rows[t] = [node, MI, into, None]
            for rt in list(self.rows):
                if self.move(rt, m): self.chase(rt)
        d, s = optag(op)[0], optag(op)[1]
        self.vv[d] = s
    def applicable(self, op):
        return op[0] != "merge" or all(self.vv.get(d, 0) >= s for d, s in op[4].items())
    def apply(self, op):
        d = optag(op)[0]
        q = self.waiting.setdefault(d, []); q.append(op)
        progress = True
        while progress:
            progress = False
            for e, qq in self.waiting.items():
                while qq and self.applicable(qq[0]):
                    self.do(qq.pop(0)); progress = True
    def triples(self):
        return frozenset((r[0], r[1], r[2]) for r in self.rows.values())

def gen(seed, ndev=3, steps=12, nodes=("a","b","c","d")):
    rng = random.Random(seed)
    devs = list(range(ndev)); seq = {d: 0 for d in devs}
    reps = {d: Replica() for d in devs}; ops = []
    for _ in range(steps):
        d = rng.choice(devs); rep = reps[d]
        for e in devs:
            if e == d: continue
            pending = [op for op in ops if optag(op)[0] == e and optag(op)[1] > rep.vv.get(e, 0)]
            for op in pending[:rng.randint(0, len(pending))]: rep.apply(op)
        if any(rep.waiting.get(e) for e in devs): continue   # device has deferred ops: wait
        seq[d] += 1; t = (d, seq[d]); r = rng.random()
        if r < 0.45:
            op = ("add", t, rng.choice(nodes), "l%d" % rng.randint(0,2), rng.choice(nodes))
        elif r < 0.6:
            ts = [x for x in rep.rows if rep.rows[x][1] != MI]
            if not ts: seq[d] -= 1; continue
            op = ("rm", tuple(sorted(rng.sample(ts, min(len(ts), rng.randint(1,2))))), t)
        else:
            a, b = rng.sample(nodes, 2)
            op = ("merge", t, a, b, dict(rep.vv))
        ops.append(op); rep.apply(op)
    return ops

def concurrent_fanout(ops):
    ms = [op for op in ops if op[0] == "merge"]
    return any(m1[2] == m2[2] and not le(m1[1], m2[4]) and not le(m2[1], m1[4])
               for m1, m2 in itertools.combinations(ms, 2))

def run(trials, orders, keep):
    stats = {True: [0,0], False: [0,0]}; example = None
    for seed in range(trials):
        ops = gen(seed)
        if not ops: continue
        fo = concurrent_fanout(ops); results = {}
        perdev = {}
        for op in ops: perdev.setdefault(optag(op)[0], []).append(op)
        for k in range(orders):
            rng = random.Random(seed*1000+k)
            queues = {d: list(v) for d, v in perdev.items()}; order = []
            while any(queues.values()):
                d = rng.choice([d for d in queues if queues[d]]); order.append(queues[d].pop(0))
            rep = Replica(keep)
            for op in order: rep.apply(op)
            assert not any(rep.waiting.values()), "deadlock"
            results.setdefault(rep.triples(), order)
        stats[fo][0] += 1
        if len(results) > 1:
            stats[fo][1] += 1
            if example is None or (not fo and example[1]): example = (seed, fo, ops, results)
    for fo in (False, True):
        n, bad = stats[fo]; print("fan-out=%s: %d histories, %d diverged" % (fo, n, bad))
    if example:
        seed, fo, ops, results = example
        print("example (seed %d, fan-out=%s):" % (seed, fo))
        for op in ops: print("  ", op)
        for tri, order in results.items():
            print("  order", [optag(o) for o in order], "->", sorted(tri))

if __name__ == "__main__":
    keep = "--keep-merges" in sys.argv
    run(1500, 6, keep)
