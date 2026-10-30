import random, itertools, sys
sys.argv = [sys.argv[0]]
import model4c as M
def concurrent_any(ops):
    ms = [op for op in ops if op[0] == "merge"]
    return any(not M.le(m1[1], m2[4]) and not M.le(m2[1], m1[4]) for m1, m2 in itertools.combinations(ms, 2))
stats = {True: [0,0], False: [0,0]}
for seed in range(2500):
    ops = M.gen(seed)
    if not ops: continue
    c = concurrent_any(ops); results = set(); perdev = {}
    for op in ops: perdev.setdefault(M.optag(op)[0], []).append(op)
    for k in range(6):
        rng = random.Random(seed*1000+k); queues = {d: list(v) for d, v in perdev.items()}; order = []
        while any(queues.values()):
            d = rng.choice([d for d in queues if queues[d]]); order.append(queues[d].pop(0))
        rep = M.Replica(False)
        for op in order: rep.apply(op)
        results.add(rep.triples())
    stats[c][0] += 1; stats[c][1] += len(results) > 1
for c in (False, True):
    print("concurrent merges=%s: %d histories, %d diverged" % (c, *stats[c]))
