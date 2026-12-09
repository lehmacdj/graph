#!/usr/bin/env python3
"""Executable model of segment compaction and of the reader rule.

Sources (storage-sync-next/):
  compaction-and-snapshots.md  History is complete (l.7-9), Merging segments
                               (l.11-19), Building a block (l.21-34),
                               Deleting segments (l.51-66), When compaction
                               runs (l.72-93)
  discovery-and-upload.md      Discovery steps 3-4 (l.11-12), After
                               compaction (l.24-30), Upload (l.65-83),
                               Uploads of history (l.87-95)
  operations.md                Forms of an operation (l.129-163)

What is modelled
----------------
One device D, seqs 1..N. Operation s has 0-2 trimmable indexes; a position is
(s, i). A segment is (lo, hi, trimmed positions); since its plaintext is fixed
by its range and forms, that triple is also its name (range + content tag).
Op s in Y is "at least as reduced" as in X when Y's trimmed indexes of s
include X's (operations.md l.137, l.145). The bucket is a set of segments, and
there is one announced head h, which only rises (except in the restore-lower
scenario).

Processes, interleaved one atomic step at a time by a random scheduler:
  U  ordinary uploads: cut, segments (never across a 16-boundary) one PUT at a
     time, then the status write that raises h to the cut's end.
  H  an interrupted upload of history: block-aligned segments (16 seqs) that
     may run above h, in the most reduced form it knows; h is never raised.
  T  a future trimmer: opens a segment, writes a variant of the same range
     with more positions trimmed (only ops <= h), then maybe deletes the
     original under the deletion rule.
  C  compactor passes (fan-in 4 or 16, optional 16-seq cap = condition 5):
     read head hc, list, fetch/open each listed segment (404 = not opened),
     build each block the 6 conditions allow (inputs = listed segments, plus
     ones this pass wrote), then delete every segment the rule allows, one
     DELETE per step. A pass may crash at any step.
  R  readers: read head, list segments ending above v, fetch those ending at
     or below the head in name (=end) order; on 404 list again; if v+1 is
     only in a segment ending above the head, read the status again (After
     compaction); otherwise judge a gap.
  L  (restore-lower scenario only) a restore writes a lower head; the
     device's next status write (case 3 of a refused write) puts it back.

Deletion-rule variants:
  spec  outranks = larger span, or same range and SOME op strictly more
        reduced (compaction-and-snapshots.md l.58-59)
  A     same range only if Y is at least as reduced at EVERY position and
        strictly more at one (review fix (a))
  B     spec, plus every witness Y must end at or below hc, the head read in
        the pass (review fix (b))
  AB    both

Properties, checked after every step:
  P1  every seq s <= h is held by some segment (l.7)
  P2  a fresh reader can read 1..h from segments ending <= h (l.9, Discovery
      step 4)
  P3  for every form of an op ever written, some segment still holds that op
      in a form at least as reduced (l.64-66)
  P4  (reported only) after activity stops, do fresh sequential passes reach
      a fixpoint, or do they keep writing and deleting?

Also: an exhaustive check of claim (a) on one range (every set of forms, and
a BFS over trimmer writes, stale and fresh passes, partial deletions, with
and without merging the range), and scripted minimal traces for (a), for a
two-segment version of (a) that the random search found (needs a compactor
whose blocks do not line up with the upload segments, e.g. fan-in 4), for (b)
and for a restore that lowers the head during a pass.

Run: python3 model.py [seconds for the random part, default 150]. The
exhaustive part takes about 90 s more.

Simplifications: one key (the replaced-key outranking case is not modelled);
no diverged copies (condition 4 always holds); trimming permission is only
"op <= head"; the 4 MiB cap is a seq count; blobs, statuses other than the
head, the 30 s listing give-up and pagination are not modelled.
"""

import itertools
import random
import sys
import time
import zlib
from collections import defaultdict

# ---------------------------------------------------------------- segments


class Seg:
    __slots__ = ("lo", "hi", "forms", "_h", "_f")

    def __init__(self, lo, hi, forms=frozenset()):
        self.lo, self.hi = lo, hi
        self.forms = frozenset(p for p in forms if lo <= p[0] <= hi)
        self._h = hash((lo, hi, self.forms))
        self._f = {}

    def __eq__(self, o):
        return (self.lo, self.hi, self.forms) == (o.lo, o.hi, o.forms)

    def __hash__(self):
        return self._h

    def __lt__(self, o):  # name order: seq end first (discovery step 3)
        return (self.hi, self.lo, sorted(self.forms)) < (
            o.hi, o.lo, sorted(o.forms))

    @property
    def span(self):
        return self.hi - self.lo + 1

    def has(self, s):
        return self.lo <= s <= self.hi

    def f(self, s):
        r = self._f.get(s)
        if r is None:
            r = self._f[s] = frozenset(p for p in self.forms if p[0] == s)
        return r

    def __repr__(self):
        t = ""
        if self.forms:
            t = "{" + ",".join("%d.%d" % p for p in sorted(self.forms)) + "}"
        return "%d-%d%s" % (self.lo, self.hi, t)


VARIANTS = ("spec", "A", "B", "AB")


def outranks(Y, X, variant, hc):
    if "B" in variant and Y.hi > hc:
        return False
    if Y.span > X.span:
        return True
    if (Y.lo, Y.hi) == (X.lo, X.hi):
        if "A" in variant:
            return Y.forms > X.forms
        return any(Y.f(s) > X.f(s) for s in range(X.lo, X.hi + 1))
    return False


def deletable(X, witnesses, variant, hc):
    """Deleting segments, l.53-60: every op of X has a witness Y."""
    for s in range(X.lo, X.hi + 1):
        if not any(Y != X and Y.has(s) and Y.f(s) >= X.f(s)
                   and outranks(Y, X, variant, hc) for Y in witnesses):
            return False
    return True


# ------------------------------------------------------------------ world


class World:
    def __init__(self, N, trimmable):
        self.N = N
        self.trimmable = trimmable  # s -> list of positions (s, i)
        self.bucket = set()
        self.head = 0
        self.ever = defaultdict(set)  # s -> op forms ever written
        self.trace = []
        self.done = False
        self.stats = defaultdict(int)

    def log(self, who, msg):
        self.trace.append((who, msg))

    def put(self, who, seg):
        self.bucket.add(seg)
        for s in range(seg.lo, seg.hi + 1):
            self.ever[s].add(seg.f(s))
        self.log(who, "PUT %r" % (seg,))

    def delete(self, who, seg, why=""):
        self.bucket.discard(seg)
        self.log(who, "DEL %r%s" % (seg, why))

    def set_head(self, who, h):
        self.head = h
        self.log(who, "HEAD=%d" % h)

    def p1(self):
        return all(any(x.has(s) for x in self.bucket)
                   for s in range(1, self.head + 1))

    def p2(self):
        h = self.head
        return all(any(x.has(s) and x.hi <= h for x in self.bucket)
                   for s in range(1, h + 1))

    def p3(self):
        for s, fs in self.ever.items():
            for f in fs:
                if f and not any(x.has(s) and x.f(s) >= f
                                 for x in self.bucket):
                    return False
        return True

    def violations(self):
        v = []
        if not self.p1():
            v.append("P1")
        if not self.p2():
            v.append("P2")
        if not self.p3():
            v.append("P3")
        return v


# -------------------------------------------------------------- processes


def blocks(N, fanin, cap):
    k = 1
    while fanin ** k <= N:
        B = fanin ** k
        if cap is not None and B > cap:
            break
        for j in range(N // B):
            yield j * B + 1, (j + 1) * B
        k += 1


def compactor_pass(w, who, variant, fanin, cap, rng=None, crash=0.0):
    """One pass over D's prefix (When compaction runs, l.76-82)."""
    def step():
        return rng is not None and rng.random() < crash

    hc = w.head
    yield
    listed = set(w.bucket)
    yield
    opened = set()
    for x in sorted(listed):
        if x in w.bucket:
            opened.add(x)
        yield
        if step():
            return
    written = []
    for lo, hi in blocks(w.N, fanin, cap):
        if hi > hc:  # 1. announced
            continue
        known = listed | set(written)
        over = [x for x in known if x.lo <= hi and x.hi >= lo]
        if any(x.span > hi - lo + 1 for x in over):  # 2. small enough
            continue
        if not all(any(x.has(s) for x in over) for s in range(lo, hi + 1)):
            continue
        if not all(x in opened or x in written for x in over):  # 3. opened
            continue
        forms = set()
        for x in over:
            forms |= {p for p in x.forms if lo <= p[0] <= hi}
        m = Seg(lo, hi, forms)  # most reduced form of each op
        if any(m == x for x in over):  # 6. something new
            continue
        w.put(who, m)
        written.append(m)
        yield
        if step():
            return
    wit = opened | set(written)
    allowed = [x for x in sorted(wit) if deletable(x, wit, variant, hc)]
    for x in allowed:
        if x in w.bucket:
            w.delete(who, x, " (pass head %d)" % hc)
        yield
        if step():
            return


def uploader(w, rng, M=None):
    u = 0
    if M is None:  # D may stop writing
        M = w.N if rng.random() < 0.5 else rng.randint(1, w.N)
    while u < M:
        c = min(M, u + rng.randint(1, 8))
        s = u + 1
        while s <= c:
            e = min(c, s + rng.randint(0, 4), ((s - 1) // 16 + 1) * 16)
            w.put("U", Seg(s, e))
            yield
            s = e + 1
        w.set_head("U", max(w.head, c))  # refused write puts a lowered
        u = c                            # head back (case 3)
        yield
        for _ in range(rng.randint(0, 6)):
            yield


def history_upload(w, rng):
    """Interrupted upload of history: 16-aligned blocks, head not raised."""
    for _ in range(rng.randint(0, 30)):
        yield
    nblk = rng.randint(1, w.N // 16)
    known = set()
    if rng.random() < 0.5:
        for s, fs in w.ever.items():
            for f in fs:
                known |= f
    for j in range(rng.randint(1, nblk)):
        lo, hi = j * 16 + 1, j * 16 + 16
        w.put("H", Seg(lo, hi, known))
        yield


def trimmer(w, who, variant, rng):
    if not w.bucket:
        return
    x = rng.choice(sorted(w.bucket))
    hc = w.head
    yield
    if x not in w.bucket:
        return
    cand = [p for s in range(x.lo, min(x.hi, hc) + 1)
            for p in w.trimmable.get(s, []) if p not in x.forms]
    if not cand:
        return
    add = rng.sample(cand, rng.choice([1, 1, 2, len(cand)]) if
                     len(cand) > 1 else 1)
    y = Seg(x.lo, x.hi, x.forms | set(add))
    w.put(who, y)
    yield
    if rng.random() < 0.7 and x in w.bucket and deletable(
            x, {x, y}, variant, hc):
        w.delete(who, x, " (trimmer)")
    yield


def reader(w, who):
    known = set()
    reread = False
    while True:
        hr = w.head
        w.stats["reader rounds"] += 1
        yield
        v = 0
        while v + 1 in known:
            v += 1
        listed = [x for x in w.bucket if x.hi > v]
        yield
        relist = False
        for x in sorted(listed):
            if x.hi > hr:
                continue
            if x not in w.bucket:
                relist = True  # 404: list again
                break
            known.update(range(x.lo, x.hi + 1))
            yield
        if relist:
            continue
        while v + 1 in known:
            v += 1
        if v < hr:
            above = any(x.has(v + 1) and x.hi > hr for x in listed)
            if above and not reread:
                reread = True  # After compaction: read the status again
                continue
            w.stats["gap judgments"] += 1
            if w.p2():
                w.stats["gap judgments while P2 held"] += 1
        reread = False
        yield
        if w.done:
            return


def restore_lower(w, rng):
    for _ in range(rng.randint(0, 60)):
        yield
    if w.head > 1:
        w.set_head("L", rng.randint(1, w.head - 1))
    yield


# -------------------------------------------------------------- scheduler


def run_once(rng, variant, scen):
    N = rng.choice([16, 16, 32, 48])
    dens = rng.choice([0.3, 0.6, 1.0])
    if scen.get("small"):  # one 16-block that never gets announced
        N, dens = 16, 1.0
    trimmable = {}
    for s in range(1, N + 1):
        k = rng.choice([0, 1, 1, 2]) if rng.random() < dens else 0
        trimmable[s] = [(s, i) for i in range(k)]
    w = World(N, trimmable)
    cap = rng.choice([None, None, 16])
    fanins = [rng.choice([4, 16]) for _ in range(3)]
    procs = {"U": uploader(w, rng)}
    if scen.get("small"):
        fanins = [16, 16, 16]
        procs = {"U": uploader(w, rng, rng.randint(3, 15))}
    if scen["history"] and rng.random() < 0.8:
        procs["H"] = history_upload(w, rng)
    if scen["lower"]:
        procs["L"] = restore_lower(w, rng)
    ntrim = rng.choice([0, 3, 10, 30]) if scen["trim"] else 0
    if scen.get("small"):
        ntrim = 30
    ncomp = 0
    nread = 0
    steps = 0
    while procs or steps < 40:
        steps += 1
        r = rng.random()
        busyC = sum(1 for k in procs if k[0] == "C")
        if r < 0.08 and busyC < 3:
            ncomp += 1
            k = "C%d" % ncomp
            fi = fanins[ncomp % 3]
            procs[k] = compactor_pass(w, k + "/f%d" % fi, variant, fi, cap,
                                      rng, 0.03)
        elif r < 0.12 and ntrim > 0:
            ntrim -= 1
            k = "T%d" % ntrim
            procs[k] = trimmer(w, k, variant, rng)
        elif r < 0.14 and nread < 2:
            nread += 1
            procs["R%d" % nread] = reader(w, "R")
        if not procs:
            if "U" not in procs and steps >= 40:
                break
            continue
        k = rng.choice(sorted(procs))
        try:
            next(procs[k])
        except StopIteration:
            del procs[k]
        if all(p[0] == "R" for p in procs) and "U" not in procs:
            w.done = True
        v = [p for p in w.violations() if p not in scen.get("ignore", ())]
        if v:
            return w, v, None
        if steps > 3000:
            break
    # quiescence: fresh sequential passes until nothing changes (P4)
    w.done = True
    for i in range(40):
        before = frozenset(w.bucket)
        n0 = len(w.trace)
        for _ in compactor_pass(w, "Q/f%d" % fanins[i % 3], variant,
                                fanins[i % 3], cap):
            pass
        v = [p for p in w.violations() if p not in scen.get("ignore", ())]
        if v:
            return w, v, None
        if len(w.trace) == n0 and frozenset(w.bucket) == before:
            return w, [], i
    return w, [], None  # did not converge


def effectful(trace):
    """Drop log lines of passes that changed nothing."""
    return [(a, m) for a, m in trace]


def random_search(variant, scen, seconds, seed):
    rng = random.Random(seed)
    t0 = time.time()
    runs = 0
    best = {}
    noconv = 0
    maxq = 0
    stats = defaultdict(int)
    while time.time() - t0 < seconds:
        runs += 1
        w, v, q = run_once(rng, variant, scen)
        for k, c in w.stats.items():
            stats[k] += c
        if not v:
            if q is None:
                noconv += 1
            else:
                maxq = max(maxq, q)
        for p in v:
            tr = effectful(w.trace)
            if p not in best or len(tr) < len(best[p][1]):
                best[p] = (w.N, tr, w.head)
    return runs, best, noconv, maxq, stats


# --------------------------------------------- exhaustive check of (a)


def one_range_forms(groups):
    """Range 1..len(groups)+1; op s has groups[s-1] trimmable indexes; the
    last op is plain. Returns the positions and all forms."""
    pos = [(s + 1, i) for s, k in enumerate(groups) for i in range(k)]
    forms = [frozenset(c) for r in range(len(pos) + 1)
             for c in itertools.combinations(pos, r)]
    return pos, forms


def exhaustive_static(groups, variant, extra_larger=False):
    """Every non-empty set S of forms of one range; one pass that opened all
    of them (allowed() grows with the opened set, so this is the most that
    any number of passes over S can delete). Returns violating S."""
    hi = len(groups) + 1
    pos, forms = one_range_forms(groups)
    segs = [Seg(1, hi, f) for f in forms]
    bad = {"P1": [], "P3": []}
    count = 0
    for r in range(1, len(segs) + 1):
        for S in itertools.combinations(segs, r):
            count += 1
            wit = set(S)
            if extra_larger:  # an untrimmed larger segment is also present
                wit.add(Seg(1, 16))
            dele = {x for x in S if deletable(x, wit, variant, 99)}
            rest = wit - dele
            if not any(x.lo == 1 and x.hi == hi for x in rest) and \
                    not extra_larger:
                bad["P1"].append(S)
            for x in dele:
                if not any(y.forms >= x.forms for y in rest):
                    bad["P3"].append(S)
                    break
    return count, bad


def monotone_check(groups, variant):
    """allowed(A) is a subset of allowed(B) for A subset of B (checked on
    all pairs of a sample). Justifies taking the full set as worst case."""
    hi = len(groups) + 1
    _, forms = one_range_forms(groups)
    segs = [Seg(1, hi, f) for f in forms]
    for r in range(1, min(len(segs), 6) + 1):
        for B in itertools.combinations(segs, r):
            dB = {x for x in B if deletable(x, set(B), variant, 99)}
            for q in range(1, r):
                for A in itertools.combinations(B, q):
                    dA = {x for x in A if deletable(x, set(A), variant, 99)}
                    if not dA <= dB:
                        return False
    return True


def exhaustive_bfs(groups, variant, buildable, limit=3_000_000):
    """State: (present forms, forms ever written, stale snapshot or None).
    Start: the untrimmed segment alone. Moves: a trimmer writes a strictly
    more trimmed variant of a present form; a pass takes a snapshot; the
    stale pass deletes any subset of what its snapshot allows (and, if the
    range is a block, first writes the merged most-reduced form of its
    snapshot); a fresh atomic pass does the same on the present set.
    Returns (states explored, first violation path or None)."""
    hi = len(groups) + 1
    pos, forms = one_range_forms(groups)
    F = len(forms)
    seg = [Seg(1, hi, f) for f in forms]
    idx = {f: i for i, f in enumerate(forms)}
    sup = [[j for j in range(F) if forms[j] > forms[i]] for i in range(F)]
    allowed = {}

    def allow(mask):
        a = allowed.get(mask)
        if a is None:
            S = {seg[i] for i in range(F) if mask >> i & 1}
            a = 0
            for i in range(F):
                if mask >> i & 1 and deletable(seg[i], S, variant, 99):
                    a |= 1 << i
            allowed[mask] = a
        return a

    def merged(mask):
        u = frozenset()
        for i in range(F):
            if mask >> i & 1:
                u |= forms[i]
        return idx[u]

    def ok(present, ever):
        if present == 0:
            return "P1"
        for i in range(F):
            if ever >> i & 1 and not any(present >> j & 1 and
                                         forms[j] >= forms[i]
                                         for j in range(F)):
                return "P3"
        return None

    def subsets(m):
        s = m
        while True:
            yield s
            if s == 0:
                return
            s = (s - 1) & m

    def pass_moves(present, ever, snap):
        if buildable:
            mi = merged(snap)
            if not (snap >> mi & 1):  # 6. something new
                present |= 1 << mi
                ever |= 1 << mi
                snap |= 1 << mi
        a = allow(snap) & present
        for d in subsets(a):
            yield present & ~d, ever

    start = (1, 1, -1)
    seen = {start: None}
    frontier = [start]
    n = 0
    while frontier:
        nxt = []
        for st in frontier:
            n += 1
            if n > limit:
                return n, None, True
            present, ever, snap = st
            moves = []
            for i in range(F):
                if present >> i & 1:
                    for j in sup[i]:
                        moves.append(("trim %r -> %r" % (seg[i], seg[j]),
                                      (present | 1 << j, ever | 1 << j,
                                       snap)))
            if snap < 0:
                moves.append(("stale pass opens %s" % fmt(present, seg),
                              (present, ever, present)))
            else:
                for p2, e2 in pass_moves(present, ever, snap):
                    moves.append(("stale pass ends, keeps %s"
                                  % fmt(p2, seg), (p2, e2, -1)))
            for p2, e2 in pass_moves(present, ever, present):
                moves.append(("fresh pass, keeps %s" % fmt(p2, seg),
                              (p2, e2, snap)))
            for lab, ns in moves:
                if ns in seen:
                    continue
                seen[ns] = (st, lab)
                bad = ok(ns[0], ns[1])
                if bad:
                    path = []
                    cur = ns
                    while seen[cur] is not None:
                        prev, l = seen[cur]
                        path.append(l)
                        cur = prev
                    return n, (bad, list(reversed(path))), False
                nxt.append(ns)
        frontier = nxt
    return n, None, False


def fmt(mask, seg):
    return "[" + " ".join(repr(seg[i]) for i in range(len(seg))
                          if mask >> i & 1) + "]"


# ------------------------------------------------------- scripted traces


def scripted_a(variant):
    """Range 1-5 (an upload segment, not a block), head 5: three trimmers
    each write one variant from the original and delete it; then one pass
    opens the three."""
    w = World(16, {})
    w.put("U", Seg(1, 5))
    w.set_head("U", 5)
    a, b, c = (1, 0), (2, 0), (3, 0)
    for k, fs in enumerate([{a, b}, {b, c}, {a, c}]):
        y = Seg(1, 5, fs)
        w.put("T%d" % k, y)
        if Seg(1, 5) in w.bucket and deletable(Seg(1, 5), {Seg(1, 5), y},
                                               variant, 5):
            w.delete("T%d" % k, Seg(1, 5))
    for _ in compactor_pass(w, "C", variant, 16, None):
        pass
    return w


def scripted_pair(variant):
    """Found by the random search: two incomparable trims of upload
    segment 7-9; a fan-in-4 pass builds block 5-8 from 3-6 and both trims
    (condition 2 allows inputs that stick out of the block)."""
    w = World(16, {})
    for x in (Seg(1, 2), Seg(3, 6), Seg(7, 9)):
        w.put("U", x)
    w.set_head("U", 9)
    w.put("T1", Seg(7, 9, {(7, 0)}))
    w.put("T2", Seg(7, 9, {(8, 0)}))
    w.delete("T2", Seg(7, 9), " (trimmer)")
    for _ in compactor_pass(w, "C", variant, 4, None):
        pass
    return w


def scripted_b(variant):
    """Head 8 with segment 1-8; an interrupted upload of history writes
    1-16; a pass opens both."""
    w = World(16, {})
    w.put("U", Seg(1, 8))
    w.set_head("U", 8)
    w.put("H", Seg(1, 16))
    for _ in compactor_pass(w, "C", variant, 16, None):
        pass
    return w


def scripted_lower(variant):
    """Head 16, segments 1-8 and 9-16; a pass reads head 16 and lists;
    a restore writes head 8; the pass merges 1-16 and deletes both."""
    w = World(16, {})
    w.put("U", Seg(1, 8))
    w.put("U", Seg(9, 16))
    w.set_head("U", 16)
    p = compactor_pass(w, "C", variant, 16, None)
    next(p)
    next(p)
    w.set_head("L", 8)
    for _ in p:
        pass
    return w


def show(w):
    return "; ".join("%s %s" % (a, m) for a, m in w.trace)


# -------------------------------------------------------------------- main


def main():
    budget = float(sys.argv[1]) if len(sys.argv) > 1 else 150.0
    out = print
    out("== Scripted minimal traces")
    for name, fn in (("(a) triangle", scripted_a),
                     ("(a') pair + block 5-8", scripted_pair),
                     ("(b) history above head", scripted_b),
                     ("restore lowers head mid-pass", scripted_lower)):
        for v in VARIANTS:
            w = fn(v)
            out("%-30s %-4s -> %-10s | %s" % (
                name, v, ",".join(w.violations()) or "ok", show(w)))
    out("")
    out("== Exhaustive, one range (claim a)")
    for groups in ([1, 1, 1], [3], [2, 1], [1, 1, 1, 1], [2, 2]):
        for v in ("spec", "A"):
            mono = monotone_check(groups, v)
            n, bad = exhaustive_static(groups, v)
            n2, bad2 = exhaustive_static(groups, v, extra_larger=True)
            ex = bad["P1"][0] if bad["P1"] else (
                bad["P3"][0] if bad["P3"] else None)
            out("trimmable per op %-10s %-4s sets=%-5d monotone=%s "
                "P1-bad=%d P3-bad=%d | with larger untrimmed segment: "
                "P3-bad=%d%s" % (
                    groups, v, n, mono, len(bad["P1"]), len(bad["P3"]),
                    len(bad2["P3"]),
                    "  e.g. %s" % (list(ex),) if ex else ""))
    for groups in ([1, 1, 1], [3], [2, 1]):
        for v in ("spec", "A"):
            for b in (False, True):
                n, res, cut = exhaustive_bfs(groups, v, b)
                if res:
                    msg = "%s after: %s" % (res[0], " / ".join(res[1]))
                else:
                    msg = "no violation" + (" (state limit)" if cut else "")
                out("BFS %-10s %-4s mergeable=%-5s states=%-7d %s" % (
                    groups, v, b, n, msg))
    out("")
    scens = [
        ("trim only", dict(history=False, trim=True, lower=False)),
        ("history only", dict(history=True, trim=False, lower=False)),
        ("trim+history", dict(history=True, trim=True, lower=False)),
        ("trim, 1 block", dict(history=False, trim=True, lower=False,
                               small=True)),
        ("restore-lower", dict(history=True, trim=True, lower=True)),
        ("restore-lower, P2 not checked",
         dict(history=True, trim=True, lower=True, ignore=("P2",))),
    ]
    per = budget / (len(scens) * len(VARIANTS))
    out("== Random interleavings (%.0f s each)" % per)
    for sname, sc in scens:
        for v in VARIANTS:
            runs, best, noconv, maxq, stats = random_search(
                v, sc, per, seed=zlib.crc32((sname + v).encode()))
            props = ",".join(sorted(best)) or "none"
            out("%-14s %-4s runs=%-6d violated=%-9s non-converging=%d "
                "max-quiescent-passes=%d readers: %s" % (
                    sname, v, runs, props, noconv, maxq, dict(stats)))
            for p in sorted(best):
                N, tr, h = best[p]
                out("   shortest %s (N=%d, %d events): %s" % (
                    p, N, len(tr),
                    "; ".join("%s %s" % e for e in tr)))


if __name__ == "__main__":
    main()
