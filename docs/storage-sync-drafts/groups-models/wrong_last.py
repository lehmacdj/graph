#!/usr/bin/env python3
"""Model of `group-wrong-last`: how devices apply a group whose stated last
seq is wrong, under each option. Stdlib only.

Options (docs/storage-sync-drafts/groups-v2.md Part 7 question 9, plus d):
  a  the first part decides the extent [b, l]
  b  the group ends where its matching parts end (the spec text today)
  c  as a, but a marker spanning more than BOUND parts is invalid
  d  as b in finding the break, but a broken run stops the device: nothing
     of that device applies from the run on (a notice), until a later
     program relaxes the rule
  d2 as d, but only when the operation that breaks the run is valid (the
     writer evidently moved on); a run broken by an invalid operation is
     handled as under b

One writer device W writes operations; readers receive W's segments in
every order, interleaved with head raises (and an upgrade where the
scenario has an operation of a kind old readers do not know). Checked:

  1. convergence: every delivery order ends in the same state;
  2. safety: a reader's version vector only ever stands at a change end of
     the canonical division (no part of a change applies alone);
  3. rebuild from the own log (replaying `op` rows) at every point of every
     order, then the rest of the events: same end state? Two variants of
     the unsettled replay rule (changes-and-groups / writing-and-applying
     line 49): the replay reads only `op` rows, or `op` and `deferred`;
     and with or without a later discovery that downloads again;
  4. a later joiner from a compacted remote (merged blocks, trimmed forms),
     with and without a snapshot taken from any reachable reader state;
  5. the writer itself (which applied its change as it wrote it), before
     and after it rebuilds from its own log.

Runs are bounded by TIME_LIMIT; results are printed as they are found.
"""

import itertools
import sys
import time
from dataclasses import dataclass, field, replace

TIME_LIMIT = 120.0  # seconds for the whole run
BOUND = 16          # option c: largest span a marker may state
BLOCK = 4           # compaction block size (16 in the spec; 4 keeps it small)
START = time.monotonic()


class OutOfTime(Exception):
    pass


def check_time():
    if time.monotonic() - START > TIME_LIMIT:
        raise OutOfTime()


@dataclass(frozen=True)
class Op:
    seq: int
    marker: tuple | None = None  # (first, last) or None
    ts: int = 0
    valid: bool = True           # False: breaks a rule (marker unreadable too)
    unknown: bool = False        # has an action kind old readers don't know
    actions: tuple = ()          # ('add', tag) / ('rm', tag)
    trimmed: bool = False        # trimmed form: same operation (Operations)


def whole(seq, ts=None, actions=None, **kw):
    return Op(seq, None, ts if ts is not None else seq * 10,
              actions=actions if actions is not None else (("add", f"W{seq}"),),
              **kw)


def part(seq, first, last, ts, **kw):
    return Op(seq, (first, last), ts, actions=(("add", f"W{seq}"),), **kw)


# --------------------------------------------------------------------------
# Where the change starting at b ends, under each option.
# Returns ('wait',), ('apply', end, valid) or ('stop',).

def next_change(avail, b, opt, knows_new):
    op = avail.get(b)
    if op is None:
        return ("wait",)
    if op.unknown and not knows_new:
        return ("wait",)
    if not op.valid:
        return ("apply", b, False)
    if op.marker is None:
        return ("apply", b, True)
    f, l = op.marker
    if opt == "c" and l - f + 1 > BOUND:
        return ("apply", b, False)          # key 6 invalid: op alone
    if f != b:
        return ("apply", b, False)          # stray part
    top = max(avail)
    if opt in ("a", "c"):
        if l > top:
            return ("wait",)
        for s in range(b + 1, l + 1):
            o = avail.get(s)
            if o is None or (o.unknown and not knows_new):
                return ("wait",)
        ok = all(avail[s].valid and avail[s].marker == (b, l)
                 and avail[s].ts == op.ts for s in range(b, l + 1))
        return ("apply", l, ok)
    # b and d: the run
    s = b + 1
    while s <= l:
        o = avail.get(s)
        if o is None:
            return ("wait",)
        matches = o.valid and o.marker == (b, l) and o.ts == op.ts
        if o.unknown and not knows_new:
            if o.marker == (b, l) and o.ts == op.ts:
                return ("wait",)            # can't judge validity yet
            matches = False                 # marker readable: run broken
        if not matches:
            break
        s += 1
    else:
        return ("apply", l, True)
    if opt == "b":
        return ("apply", s - 1, False)
    if opt == "d2" and not avail[s].valid:
        return ("apply", s - 1, False)      # damage, not evidence: as b
    return ("stop",)


# --------------------------------------------------------------------------

@dataclass
class Device:
    opt: str
    knows_new: bool = False
    full_log: bool = True
    received: dict = field(default_factory=dict)  # seq -> Op, above vv
    oprows: dict = field(default_factory=dict)    # seq -> Op, applied
    vv: int = 0
    head: int = 0
    live: set = field(default_factory=set)
    tomb: set = field(default_factory=set)
    ends: list = field(default_factory=list)      # change ends it stood at
    stopped: bool = False
    invalid: int = 0

    def state(self):
        return (frozenset(self.live), frozenset(self.tomb), self.vv)

    def apply_actions(self, ops):
        for o in ops:
            for kind, tag in o.actions:
                if kind == "add":
                    if tag not in self.tomb:
                        self.live.add(tag)
                else:
                    self.live.discard(tag)
                    self.tomb.add(tag)

    def run(self, avail_fn=None, head=None):
        """Apply every change that can apply."""
        while True:
            check_time()
            h = self.head if head is None else head
            avail = {s: o for s, o in
                     (avail_fn() if avail_fn else self.received).items()
                     if s <= h and s > self.vv}
            r = next_change(avail, self.vv + 1, self.opt, self.knows_new)
            if r[0] == "wait":
                self.stopped = False
                return
            if r[0] == "stop":
                self.stopped = True
                return
            _, end, ok = r
            ops = [avail[s] for s in range(self.vv + 1, end + 1)]
            if ok:
                self.apply_actions(ops)
            else:
                self.invalid += len(ops)
            for o in ops:
                self.oprows[o.seq] = o
                self.received.pop(o.seq, None)
            self.vv = end
            self.ends.append(end)

    def deliver(self, ops):
        for o in ops:
            if o.seq > self.vv and o.seq not in self.received:
                self.received[o.seq] = o
        self.run()

    def raise_head(self, h):
        self.head = max(self.head, h)
        self.run()

    def upgrade(self):
        self.knows_new = True
        self.run()

    def rebuild(self, variant):
        """Replay own `op` rows (rebuilding-and-recovery steps 1 to 3)."""
        rows = dict(self.oprows)
        deferred = dict(self.received)
        self.live, self.tomb, self.vv = set(), set(), 0
        self.oprows, self.ends = {}, []
        if variant == "op+deferred":
            self.received = {**rows, **deferred}
            self.run(head=10**18)
            # whatever is left above vv stays deferred
            self.received = {s: o for s, o in self.received.items()
                             if s > self.vv}
        else:  # "op-only": replay rows, then retry deferred alone
            self.received = rows
            self.run(head=10**18)
            leftover_rows = {s for s in self.received if s > self.vv}
            self.received = dict(deferred)   # rows above vv are not consulted
            self.run()
            return leftover_rows
        return set()


# --------------------------------------------------------------------------
# Scenarios. Each gives W's operations, segments (seq ranges), head raises,
# the writer's own division into changes, and whether an upgrade exists.

def seg_ops(ops, lo, hi):
    return tuple(o for o in ops if lo <= o.seq <= hi)


SCENARIOS = {}


def scenario(name, ops, segs, heads, writer_changes, upgrade=False, note=""):
    SCENARIOS[name] = dict(ops={o.seq: o for o in ops}, segs=segs,
                           heads=heads, writer_changes=writer_changes,
                           upgrade=upgrade, note=note)


base = [whole(s) for s in range(1, 8)]

scenario(
    "S1 wrong last, inside the log",
    base + [part(8, 8, 12, 80), part(9, 8, 12, 80),
            whole(10, actions=(("add", "W10"), ("rm", "W8"))),
            whole(11), whole(12), whole(13)],
    [(1, 4), (5, 8), (9, 10), (11, 13)], [9, 13],
    [[s] for s in range(1, 8)] + [[8, 9]] + [[s] for s in range(10, 14)],
    note="8,9 carry [8,12]; 10..13 are ordinary changes (groups-v2 Q9)")

scenario(
    "S2 wrong last, beyond the writer's seq",
    base + [part(8, 8, 5000, 80), part(9, 8, 5000, 80)]
    + [whole(s) for s in range(10, 14)],
    [(1, 4), (5, 8), (9, 10), (11, 13)], [9, 13],
    [[s] for s in range(1, 8)] + [[8, 9]] + [[s] for s in range(10, 14)],
    note="8,9 carry [8,5000]")

scenario(
    "S3 valid group (control)",
    base + [part(8, 8, 10, 80), part(9, 8, 10, 80), part(10, 8, 10, 80),
            whole(11)],
    [(1, 4), (5, 8), (9, 10), (11, 11)], [7, 11],
    [[s] for s in range(1, 8)] + [[8, 9, 10], [11]])

scenario(
    "S4 damaged middle part",
    base + [part(8, 8, 10, 80), Op(9, None, 80, valid=False,
                                   actions=(("add", "W9"),)),
            part(10, 8, 10, 80), whole(11)],
    [(1, 4), (5, 8), (9, 10), (11, 11)], [7, 11],
    [[s] for s in range(1, 8)] + [[8, 9, 10], [11]],
    note="9 is invalid (its marker unreadable); the last is right")

scenario(
    "S5 wrong last, next op of an unknown kind",
    base + [part(8, 8, 12, 80), part(9, 8, 12, 80),
            whole(10, unknown=True), whole(11), whole(12), whole(13)],
    [(1, 4), (5, 8), (9, 10), (11, 13)], [9, 13],
    [[s] for s in range(1, 8)] + [[8, 9]] + [[s] for s in range(10, 14)],
    upgrade=True,
    note="10 has no marker and a kind old readers defer (it lands in "
         "`deferred`, not `op`)")

scenario(
    "S6 part of an unknown kind inside a valid group",
    base + [part(8, 8, 10, 80), part(9, 8, 10, 80),
            part(10, 8, 10, 80, unknown=True), whole(11)],
    [(1, 4), (5, 8), (9, 10), (11, 11)], [7, 11],
    [[s] for s in range(1, 8)] + [[8, 9, 10], [11]], upgrade=True)

scenario(
    "S7 parts with different timestamps",
    base + [part(8, 8, 9, 80), part(9, 8, 9, 81), whole(10)],
    [(1, 4), (5, 8), (9, 10)], [7, 10],
    [[s] for s in range(1, 8)] + [[8, 9], [10]])


# --------------------------------------------------------------------------

def events_for(sc):
    ev = [("seg", s) for s in sc["segs"]] + [("head", h) for h in sc["heads"]]
    if sc["upgrade"]:
        ev.append(("upgrade", None))
    return ev


def orders(sc):
    """Every order of the events with the head raises in increasing order."""
    ev = events_for(sc)
    for perm in itertools.permutations(ev):
        hs = [e[1] for e in perm if e[0] == "head"]
        if hs == sorted(hs):
            yield perm


def do_event(dev, sc, e):
    kind, arg = e
    if kind == "seg":
        dev.deliver(seg_ops(list(sc["ops"].values()), *arg))
    elif kind == "head":
        dev.raise_head(arg)
    else:
        dev.upgrade()


def canonical(sc, opt):
    """Division and state with everything known (upgraded, final head)."""
    d = Device(opt, knows_new=True)
    d.deliver(list(sc["ops"].values()))
    d.raise_head(max(sc["heads"]))
    return d


def summarize(dev, sc):
    applied, nothing, held = [], [], []
    seqs = sorted(sc["ops"])
    for s in seqs:
        if s > dev.vv:
            held.append(s)
    return dict(vv=dev.vv, live=sorted(dev.live), tomb=sorted(dev.tomb),
                held=held, stopped=dev.stopped, invalid_ops=dev.invalid)


def compact(sc, head):
    """Merged segments of blocks of BLOCK (one level), as the compaction
    chapter allows: block <= head, covered by segments of span <= BLOCK.
    Merged ops are given in trimmed form to cover the form rule too."""
    segs = list(sc["segs"])
    merged = []
    for j in range(0, head // BLOCK):
        lo, hi = j * BLOCK + 1, (j + 1) * BLOCK
        over = [s for s in segs if s[1] >= lo and s[0] <= hi]
        covered = set()
        for s in over:
            covered |= set(range(s[0], s[1] + 1))
        if all(s[1] - s[0] + 1 <= BLOCK for s in over) and \
                set(range(lo, hi + 1)) <= covered and hi <= head:
            merged.append((lo, hi))
    keep = [s for s in segs
            if not any(m[0] <= s[0] and s[1] <= m[1] and
                       (m[1] - m[0]) > (s[1] - s[0]) for m in merged)]
    return sorted(set(merged + keep))


def trimmed_ops(sc, lo, hi):
    return tuple(replace(o, trimmed=True) for o in sc["ops"].values()
                 if lo <= o.seq <= hi)


def writer_state(sc, opt, rebuild):
    """W applied its changes as it wrote them. After a rebuild it replays
    its own rows by the option's rule (under d: refuses, keeps its data)."""
    w = Device(opt, knows_new=True)
    if not rebuild or opt in ("d", "d2"):
        for ch in sc["writer_changes"]:
            w.apply_actions([sc["ops"][s] for s in ch])
        w.vv = max(sc["ops"])
        if rebuild and opt in ("d", "d2"):
            # does a replay meet a broken run? then it refuses
            t = Device(opt, knows_new=True)
            t.received = dict(sc["ops"])
            t.run(head=10**18)
            if t.stopped:
                return w.state(), "rebuild refused (broken group in own log)"
            return t.state(), "rebuilt"
        return w.state(), "as written"
    w.received = dict(sc["ops"])
    w.run(head=10**18)
    return w.state(), "rebuilt" + (" (own entry stuck below its last seq)"
                                   if w.vv < max(sc["ops"]) else "")


def analyse(name, sc, opt, out):
    canon = canonical(sc, opt)
    canon_ends = set(canon.ends)
    finals = {}
    unsafe = []
    reachable = set()
    snapshots = {}
    rebuild_bad = {"op+deferred": [], "op-only": [],
                   "op-only, then a discovery": []}
    n = 0
    for perm in orders(sc):
        check_time()
        n += 1
        dev = Device(opt)
        for i, e in enumerate(perm):
            do_event(dev, sc, e)
            if not set(dev.ends) <= canon_ends:
                unsafe.append((perm, dev.ends))
            st = dev.state()
            if st not in snapshots:
                snapshots[st] = (dev.live.copy(), dev.tomb.copy(), dev.vv,
                                 dev.knows_new)
            # rebuild at this point, then the rest of the events
            for variant in rebuild_bad:
                r = Device(opt, knows_new=dev.knows_new)
                r.received, r.oprows = dict(dev.received), dict(dev.oprows)
                r.vv, r.head = dev.vv, dev.head
                r.live, r.tomb = set(dev.live), set(dev.tomb)
                before = (r.state(), r.stopped)
                r.rebuild("op+deferred" if variant == "op+deferred"
                          else "op-only")
                if variant == "op-only, then a discovery":
                    # discovery lists segments ending above vv, and fetches
                    # those whose operations aren't all in deferred
                    r.deliver([o for o in sc["ops"].values()
                               if o.seq > r.vv and o.seq <= r.head])
                for e2 in perm[i + 1:]:
                    do_event(r, sc, e2)
                full = Device(opt, knows_new=dev.knows_new)
                for e2 in perm:
                    do_event(full, sc, e2)
                if r.state() != full.state():
                    rebuild_bad[variant].append(
                        (perm[:i + 1], before[0][2], r.vv, full.vv))
        finals.setdefault(dev.state(), []).append(perm)
        reachable.add(dev.state())
    # joiner from the compacted remote
    final_head = max(sc["heads"])
    comp = compact(sc, final_head)
    join_states = set()
    upg = sc["upgrade"]
    snaps = [None] + list(snapshots.values())
    for snap in snaps:
        for perm in itertools.permutations(comp):
            check_time()
            j = Device(opt, knows_new=True if upg else False)
            if snap is not None:
                live, tomb, vv, kn = snap
                j.live, j.tomb, j.vv = set(live), set(tomb), vv
            j.head = final_head
            for seg in perm:
                j.deliver(trimmed_ops(sc, *seg))
            join_states.add(j.state())
    # what an upgraded reader that saw everything ends in
    ref = Device(opt, knows_new=True)
    ref.deliver(list(sc["ops"].values()))
    ref.raise_head(final_head)
    w0, w0n = writer_state(sc, opt, rebuild=False)
    w1, w1n = writer_state(sc, opt, rebuild=True)
    res = dict(
        orders=n,
        distinct_final_states=len(finals),
        final=summarize(ref, sc) if len(finals) == 1 else
        [dict(vv=s[2], live=sorted(s[0])) for s in finals],
        unsafe=len(unsafe),
        rebuild_mismatch={k: len(v) for k, v in rebuild_bad.items()},
        rebuild_example={k: v[0] for k, v in rebuild_bad.items() if v},
        compacted_remote=comp,
        joiner_states=len(join_states),
        joiner_matches=join_states <= {ref.state()}
        if upg else join_states <= set(finals),
        snapshots_tried=len(snaps),
        writer_equals_readers=w0 == ref.state(),
        writer_after_rebuild=w1n,
        writer_after_rebuild_equals=w1 == ref.state(),
    )
    out(name, opt, res)
    return res


def main():
    results = {}

    def out(name, opt, res):
        print(f"\n== {name} | option {opt}", flush=True)
        for k, v in res.items():
            print(f"   {k}: {v}", flush=True)

    try:
        for name, sc in SCENARIOS.items():
            print(f"\n######## {name}: {sc['note']}", flush=True)
            for opt in ("a", "b", "c", "d", "d2"):
                results[(name, opt)] = analyse(name, sc, opt, out)
    except OutOfTime:
        print(f"\n!! time limit {TIME_LIMIT}s reached; results above are "
              "partial", flush=True)
    print("\nSUMMARY (one line per scenario and option)")
    print("scenario | opt | orders | final states | unsafe | joiner ok | "
          "vv | applied-as-nothing | held | rebuild mismatches "
          "(op+deferred/op-only/op-only+discovery) | writer after rebuild")
    for (name, opt), r in results.items():
        f = r["final"]
        rm = r["rebuild_mismatch"]
        print(f"{name.split()[0]} | {opt} | {r['orders']} | "
              f"{r['distinct_final_states']} | {r['unsafe']} | "
              f"{r['joiner_matches']} | {f['vv']} | {f['invalid_ops']} | "
              f"{f['held']} | {rm['op+deferred']}/{rm['op-only']}/"
              f"{rm['op-only, then a discovery']} | "
              f"{r['writer_after_rebuild']}"
              f"{' = readers' if r['writer_after_rebuild_equals'] else ' != readers'}")
    print(f"\nelapsed {time.monotonic() - START:.1f}s; "
          f"{len(results)} scenario-option pairs done", flush=True)


if __name__ == "__main__":
    main()
