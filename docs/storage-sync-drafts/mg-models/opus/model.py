"""Model of three merge designs over an add-wins edge set.

C1 forwarding (union classes, representative rule), C2 copy + stub edge,
C4 merge action with a seen version vector, moving seen tags, route rule.
Edges only (data is handled by explicit set-data in every design).
"""
import random, sys, itertools

MI = "MI"  # merged-into system label

class Op:
    def __init__(self, dev, seq, actions):
        self.dev, self.seq, self.actions = dev, seq, actions
    @property
    def id(self): return (self.dev, self.seq)

def tags_of(ops):
    for op in ops:
        for i, a in enumerate(op.actions):
            yield (op.dev, op.seq, i), a

# ---------- C2: copy + stub (plain OR-set) ----------
def state_orset(ops):
    adds, dead = {}, set()
    for t, a in tags_of(ops):
        if a[0] == 'add': adds[t] = a[1]
        elif a[0] == 'rem': dead |= set(a[1])
    live = {t: e for t, e in adds.items() if t not in dead}
    return live

def visible(live):
    return set(live.values())

def c2_mg(live, a, b):
    acts = []
    vis = visible(live)
    ren = lambda n: b if n == a else n
    touched = {}
    for t, e in live.items():
        if a in e: touched.setdefault(e, []).append(t)
    for e, ts in sorted(touched.items()):
        m = tuple(ren(x) for x in e)
        if m not in vis: acts.append(('add', m)); vis.add(m)
        acts.append(('rem', sorted(ts)))
    acts.append(('add', (a, MI, b)))
    return acts

# ---------- C1: forwarding ----------
def state_c1(ops):
    live = state_orset([Op(o.dev, o.seq, [x if x[0] != 'fwd' else ('nop',) for x in o.actions]) for o in ops])
    pairs = [x for o in ops for x in o.actions if x[0] == 'fwd']
    parent = {}
    def find(x):
        while parent.get(x, x) != x: x = parent[x]
        return x
    for _, n, into in pairs:
        rn, ri = find(n), find(into)
        if rn != ri: parent[rn] = ri
    comps = {}
    for _, n, into in pairs:
        for x in (n, into): comps.setdefault(find(x), set()).add(x)
    away = {n for _, n, _ in pairs}
    rep = {}
    for root, mem in comps.items():
        cand = sorted(m for m in mem if m not in away) or sorted(mem)
        for m in mem: rep[m] = cand[0]
    R = lambda x: rep.get(x, x)
    return {t: tuple(R(x) for x in e) for t, e in live.items()}

# ---------- C4: merge with seen version vector ----------
def covers(seen, t):
    d, s, i = t
    return s <= seen.get(d, 0)

def c4_merges(ops):
    ms = []
    for op in ops:
        for i, a in enumerate(op.actions):
            if a[0] == 'merge':
                ms.append(dict(tag=(op.dev, op.seq, i), a=a[1], b=a[2], seen=a[3]))
    return ms

def route(t, n0, merges, depth=0):
    """Where node position n0 of the edge with tag t ends up, given merges."""
    assert depth < 50, "route recursion too deep"
    cur, steps, path = n0, 0, []
    while True:
        cands = []
        for M in merges:
            if M['a'] != cur or not covers(M['seen'], t): continue
            sub = [N for N in merges if covers(M['seen'], N['tag'])]
            if route(t, n0, sub, depth + 1) == cur: cands.append(M)
        if not cands: return cur
        M = max(cands, key=lambda M: M['tag'])   # fan-out tie: largest tag
        path.append(cur)
        if M['b'] in path:                        # cycle rule: smallest id on it
            return min(path[path.index(M['b']):])
        cur = M['b']; steps += 1
        assert steps < 50, "route loops"

def state_c4(ops):
    adds, dead = {}, set()
    merges = c4_merges(ops)
    for t, a in tags_of(ops):
        if a[0] == 'add': adds[t] = a[1]
        elif a[0] == 'rem': dead |= set(a[1])
        elif a[0] == 'merge': adds[t] = (a[1], MI, a[2])   # the stub edge
    live = {}
    for t, e in adds.items():
        if t in dead: continue
        live[t] = tuple(route(t, x, merges) if x != MI else x for x in e)
    return live

# ---------- devices ----------
class Dev:
    def __init__(self, name, design):
        self.name, self.design, self.ops, self.seq = name, design, {}, 0
    def state(self):
        ops = list(self.ops.values())
        return {'C1': state_c1, 'C2': state_orset, 'C4': state_c4}[self.design](ops)
    def vv(self):
        v = {}
        for (d, s) in self.ops: v[d] = max(v.get(d, 0), s)
        return v
    def write(self, actions):
        self.seq += 1
        op = Op(self.name, self.seq, actions); self.ops[op.id] = op
    def add(self, e): self.write([('add', e)])
    def rm(self, e):
        ts = sorted(t for t, x in self.state().items() if x == e)
        if ts: self.write([('rem', ts)])
    def mg(self, a, b):
        if self.design == 'C2': self.write(c2_mg(self.state(), a, b))
        elif self.design == 'C1': self.write([('fwd', a, b)])
        else:
            v = self.vv(); v[self.name] = self.seq  # own earlier ops
            self.write([('merge', a, b, v)])
    def pull(self, other):
        self.ops.update(other.ops)

def show(live):
    return sorted({e for e in live.values()})

def scenario(name, fn):
    print("##", name)
    for d in ('C1', 'C2', 'C4'):
        A, B = Dev('A', d), Dev('B', d)
        fn(A, B)
        A.pull(B); B.pull(A)
        assert show(A.state()) == show(B.state())
        print(f"  {d}: {show(A.state())}")

def base(A, B, edges):
    for e in edges: A.add(e)
    B.pull(A)

S = [
 ("concurrent add to a", lambda A, B: (base(A, B, [('x','l','a'), ('b','m','y')]), A.mg('a','b'), B.add(('a','n','z')))),
 ("concurrent removal of a's edge", lambda A, B: (base(A, B, [('x','l','a'), ('a','k','w')]), A.mg('a','b'), B.rm(('a','k','w')))),
 ("concurrent removal of b's duplicate", lambda A, B: (base(A, B, [('x','l','a'), ('x','l','b')]), A.mg('a','b'), B.rm(('x','l','b')))),
 ("opposite merges", lambda A, B: (base(A, B, [('x','l','a'), ('y','m','b')]), A.mg('a','b'), B.mg('b','a'))),
 ("concurrent chain a->b, b->c", lambda A, B: (base(A, B, [('x','l','a'), ('y','m','b'), ('z','n','c')]), A.mg('a','b'), B.mg('b','c'))),
 ("sequential chain", lambda A, B: (base(A, B, [('x','l','a'), ('y','m','b'), ('z','n','c')]), A.mg('a','b'), B.pull(A), B.mg('b','c'))),
 ("fan-out a->b, a->c", lambda A, B: (base(A, B, [('x','l','a'), ('y','m','b'), ('z','n','c')]), A.mg('a','b'), B.mg('a','c'))),
 ("merge into the merged-away node: A a->b, B q->a", lambda A, B: (base(A, B, [('x','l','a'), ('q','n','w')]), A.mg('a','b'), B.mg('q','a'))),
 ("label use: A merges label a into b, B adds x -a-> y", lambda A, B: (base(A, B, [('p','a','q')]), A.mg('a','b'), B.add(('x','a','y')))),
 ("same merge on both", lambda A, B: (base(A, B, [('x','l','a')]), A.mg('a','b'), B.mg('a','b'))),
]
if __name__ == '__main__':
    for n, f in S: scenario(n, f)

# ---------- random: C4 well-defined and order-independent of delivery ----------
STEPS = 30
def rand_run(seed, design="C4"):
    rnd = random.Random(seed)
    nodes = list('abcdef')
    devs = [Dev(n, design) for n in 'ABC']
    for step in range(STEPS):
        d = rnd.choice(devs)
        r = rnd.random()
        if r < 0.3: d.pull(rnd.choice(devs))
        elif r < 0.6: d.add(tuple(rnd.choice(nodes) for _ in range(3)))
        elif r < 0.75:
            vis = show(d.state())
            if vis: d.rm(rnd.choice(vis))
        else:
            stubs = {e[0] for e in show(d.state()) if e[1] == MI}
            cand = [n for n in nodes if n not in stubs]
            if len(cand) < 2: continue
            a, b = rnd.sample(cand, 2)
            d.mg(a, b)
    allops = {}
    for d in devs: allops.update(d.ops)
    return list(allops.values())

def deliver_orders(ops, rnd, k):
    # random interleavings respecting per-device seq order; evaluate prefixes
    by = {}
    for o in sorted(ops, key=lambda o: o.id): by.setdefault(o.dev, []).append(o)
    for _ in range(k):
        q = {d: list(v) for d, v in by.items()}; out = []
        while any(q.values()):
            d = rnd.choice([d for d in q if q[d]]); out.append(q[d].pop(0))
        yield out

if __name__ == '__main__':
    import time
    t0 = time.time(); n = 0
    for seed in range(400):
        if time.time() - t0 > 60: break
        ops = rand_run(seed)
        final = show(state_c4(ops))
        for order in deliver_orders(ops, random.Random(seed), 3):
            # incremental view: evaluating any prefix must not crash; final equal
            for k in range(1, len(order) + 1): state_c4(order[:k])
            assert show(state_c4(order)) == final
        n += 1
    print(f"random C4 histories checked: {n}, {time.time()-t0:.1f}s")
