#!/usr/bin/env python3
"""Model of the merge rules, the clock and the local state of storage-sync-next.

Sources: storage-sync-next/merge-semantics.md, identifiers-and-clocks.md,
writing-and-applying-changes.md (Applying a change, Tombstones) and
compaction-and-snapshots.md (Snapshot format 1, Starting from a snapshot).

Several devices write changes (one operation each) by the writer rules of
Merge semantics, on whatever state they have applied. A bucket holds the
announced operations. Each device applies other devices' operations in seq
order, in random interleavings, with the drift rule, and some devices prune
covered tombstones or start from a snapshot built at a version vector. Some
operations are invalid (applied as nothing), some lists name tags that never
arrive, some set-data actions list their own tag or tags of other nodes, and
some operations carry the import flag and add-node times.

Checked, for every run:

  converge   once every operation has been applied everywhere, every device
             holds the same live tags, data versions, node times and
             uncovered tombstones;
  function   that state equals the one computed directly from the set of
             operations (created tags minus listed tags; times as min/max);
  hlc-own    each device's timestamps increase with its seq;
  hlc-cause  every change a device writes has a larger timestamp than every
             change it had applied;
  drift      every change is applied when its wall time is at most maxDrift
             ahead of the receiver's physical clock;
  no-stuck   every deferred change applies once real time catches up.

Variants, each expected to break a property the text says it would:

  drop-times       drop a node's times when it stops existing
                   (the alternative to "times are kept", deleted-node-times)
  skip-advance     apply a change that is too far ahead without advancing
                   the clock (identifiers-and-clocks, Drift)
  cap-advance      apply such a change at once, with the receive rule
                   capped at now + maxDrift

A separate check applies operations a second time (idempotence-requirement):
with every tombstone kept, applying an operation again changes nothing; once
covered tombstones are pruned, applying an add again can bring back a fact
that a removal killed. Version 1 never applies an operation twice, so the
pruning rule is safe, but a rule that required idempotence would forbid it.

Not modelled: segments, compaction, encryption, blobs, unknown kinds
(deferred for an upgrade), renumbering beyond the one variant, mg and the
other commands that rearrange facts. Node ids and hashes are small integers.
"""
import random
import sys
from collections import defaultdict

MAX_DRIFT = 60
COUNTER_LIMIT = 4  # stands in for 2^32 so that the overflow rule runs
NODES = list(range(6))
HASHES = [None, 'a', 'b', 'c']  # None is a deletion


STATS = defaultdict(int)


def ts_key(op):
    return (op['wall'], op['counter'], op['device'])


# ---------------------------------------------------------------- clock

def local_event(clock, now):
    wall, counter = clock
    if now > wall:
        return (now, 0)
    if counter + 1 >= COUNTER_LIMIT:
        return (wall + 1, 0)
    return (wall, counter + 1)


def bump(w, c):
    return (w + 1, 0) if c + 1 >= COUNTER_LIMIT else (w, c + 1)


def receive(clock, now, rw, rc, variant):
    if variant == 'cap-advance':
        rw = min(rw, now + MAX_DRIFT)
    return max((now, 0), bump(*clock), bump(rw, rc))


# ---------------------------------------------------------------- state

class State:
    """The local tables of one device."""

    def __init__(self):
        self.edge = {}       # tag -> (s, l, o)
        self.node = {}       # tag -> n
        self.data = {}       # tag -> (n, hash, ts)
        self.tomb = set()    # killed tags
        self.ctime = {}      # n -> time
        self.mtime = {}      # n -> time
        self.vv = defaultdict(int)

    # reads ------------------------------------------------------------
    def exists(self, n):
        if n == 0:
            return True
        if n in self.node.values():
            return True
        for (s, l, o) in self.edge.values():
            if n in (s, l, o):
                return True
        return any(dn == n and h is not None
                   for (dn, h, _) in self.data.values())

    def versions(self, n):
        return {t: h for t, (dn, h, _) in self.data.items() if dn == n}

    def value(self, n):
        contents = set(self.versions(n).values())
        hashes = {h for h in contents if h is not None}
        if not hashes:
            return ('none',)
        if len(contents) == 1:
            return ('one', next(iter(hashes)))
        return ('conflict', frozenset(contents))

    def edges(self):
        out = defaultdict(set)
        for t, e in self.edge.items():
            out[e].add(t)
        return out

    # writes -----------------------------------------------------------
    def kill(self, tag):
        self.edge.pop(tag, None)
        self.node.pop(tag, None)
        self.data.pop(tag, None)
        self.tomb.add(tag)

    def apply(self, op, variant=None):
        ts = (op['wall'], op['counter'])
        if not op['valid']:
            return
        touched = set()
        for i, a in enumerate(op['actions']):
            tag = (op['device'], op['seq'], i)
            k = a[0]
            if k == 'add_edge':
                _, s, l, o = a
                if tag not in self.tomb:
                    self.edge[tag] = (s, l, o)
                touched |= {s, o}
            elif k == 'add_node':
                _, n, t = a
                if tag not in self.tomb:
                    self.node[tag] = n
                touched.add(n)
                give = min(t, ts) if t is not None else (
                    None if op['import'] else ts)
                if give is not None:
                    self.ctime[n] = min(self.ctime.get(n, give), give)
                if t is not None:
                    tt = min(t, ts)
                    self.mtime[n] = max(self.mtime.get(n, tt), tt)
            elif k in ('rm_edge', 'rm_node'):
                for t in a[-1]:
                    self.kill(t)
                if k == 'rm_edge':
                    touched |= {a[1], a[3]}
                else:
                    touched.add(a[1])
            elif k == 'set':
                _, n, h, replaces = a
                for t in replaces:
                    self.kill(t)
                if tag not in self.tomb:
                    self.data[tag] = (n, h, ts)
                touched.add(n)
        if not op['import']:
            for n in touched:
                self.mtime[n] = max(self.mtime.get(n, ts), ts)
        if variant == 'drop-times':
            for n in list(self.ctime):
                if not self.exists(n):
                    self.ctime.pop(n, None)
                    self.mtime.pop(n, None)

    def observable(self):
        """What devices must agree on. Tombstones only where uncovered."""
        return (frozenset(self.edge.items()), frozenset(self.node.items()),
                frozenset(self.data.items()),
                frozenset(t for t in self.tomb if t[1] > self.vv[t[0]]),
                frozenset(self.ctime.items()), frozenset(self.mtime.items()))


def reference(ops):
    """The state computed directly from a set of operations."""
    s = State()
    created = {}
    killed = set()
    for op in ops:
        s.vv[op['device']] = max(s.vv[op['device']], op['seq'])
        if not op['valid']:
            continue
        for i, a in enumerate(op['actions']):
            tag = (op['device'], op['seq'], i)
            if a[0] in ('add_edge', 'add_node', 'set'):
                created[tag] = (op, a)
            if a[0] in ('rm_edge', 'rm_node'):
                killed |= set(a[-1])
            if a[0] == 'set':
                killed |= set(a[3])
    for tag, (op, a) in created.items():
        if tag in killed:
            continue
        ts = (op['wall'], op['counter'])
        if a[0] == 'add_edge':
            s.edge[tag] = a[1:]
        elif a[0] == 'add_node':
            s.node[tag] = a[1]
        else:
            s.data[tag] = (a[1], a[2], ts)
    s.tomb = set(killed)
    # times, as min/max over the whole set
    for op in ops:
        if not op['valid']:
            continue
        ts = (op['wall'], op['counter'])
        for a in op['actions']:
            if a[0] == 'add_node':
                n, t = a[1], a[2]
                give = min(t, ts) if t is not None else (
                    None if op['import'] else ts)
                if give is not None:
                    s.ctime[n] = min(s.ctime.get(n, give), give)
                if t is not None:
                    tt = min(t, ts)
                    s.mtime[n] = max(s.mtime.get(n, tt), tt)
            if not op['import']:
                ns = {'add_edge': lambda a: {a[1], a[3]},
                      'rm_edge': lambda a: {a[1], a[3]},
                      'add_node': lambda a: {a[1]},
                      'rm_node': lambda a: {a[1]},
                      'set': lambda a: {a[1]}}[a[0]](a)
                for n in ns:
                    s.mtime[n] = max(s.mtime.get(n, ts), ts)
    return s


# ---------------------------------------------------------------- devices

class Device:
    def __init__(self, name, skew, rng, variant, prunes):
        self.name = name
        self.skew = skew
        self.rng = rng
        self.variant = variant
        self.prunes = prunes
        self.state = State()
        self.clock = (0, 0)
        self.next_seq = 1
        self.uploaded = 0      # announced own seq
        self.own = []          # own ops
        self.inbox = {}        # (device, seq) -> op, received not applied
        self.max_applied = None
        self.violations = []

    def now(self, t):
        return t + self.skew

    # writing ------------------------------------------------------------
    def write(self, t, bucket_ops):
        rng = self.rng
        st = self.state
        acts = []
        imp = rng.random() < 0.08
        n = rng.choice(NODES)

        def ensure(x):
            if not st.exists(x) and not any(
                    a[0] == 'add_node' and a[1] == x for a in acts):
                acts.append(('add_node', x, None))

        r = rng.random()
        if r < 0.3:
            s, l, o = rng.choice(NODES), rng.choice(NODES), rng.choice(NODES)
            ensure(s)
            ensure(o)
            acts.append(('add_edge', s, l, o))
        elif r < 0.45:
            es = st.edges()
            if es:
                e = rng.choice(sorted(es))
                acts.append(('rm_edge',) + e + (sorted(es[e]),))
        elif r < 0.55:  # delete a node
            for e, tags in sorted(st.edges().items()):
                if n in e:
                    acts.append(('rm_edge',) + e + (sorted(tags),))
            ntags = sorted(t2 for t2, x in st.node.items() if x == n)
            if ntags:
                acts.append(('rm_node', n, ntags))
            acts.append(('set', n, None, sorted(st.versions(n))))
        elif r < 0.85:  # set data, or resolve a conflict
            h = rng.choice(HASHES)
            val = st.value(n)
            unchanged = (val == ('one', h)) or (h is None and val == ('none',))
            if val[0] == 'conflict' or not unchanged:
                if h is not None:
                    ensure(n)
                acts.append(('set', n, h, sorted(st.versions(n))))
        elif r < 0.92:
            t0 = (max(0, t - rng.randint(0, 500)), 0)
            acts.append(('add_node', n, t0 if rng.random() < 0.7 else None))
        else:  # odd but valid: lists of tags that never arrive, other nodes,
            # its own tag
            seq = self.next_seq
            ghost = (rng.choice(['A', 'B', 'C', 'Z']), rng.randint(1, 40),
                     rng.randint(0, 2))
            other = sorted(st.data)[:1]
            acts.append(('set', n, rng.choice(HASHES),
                         sorted({ghost, (self.name, seq, 0)} | set(other))))
        if imp:
            acts = [('add_node', a[1], (max(0, t - rng.randint(0, 900)), 0))
                    if a[0] == 'add_node' else a for a in acts]
        if not acts:
            return
        self.clock = local_event(self.clock, self.now(t))
        op = {'device': self.name, 'seq': self.next_seq,
              'wall': self.clock[0], 'counter': self.clock[1],
              'import': imp, 'actions': acts,
              'valid': rng.random() > 0.05}
        if not op['valid']:
            # an invalid change is written by a buggy writer: its timestamp
            # is anything, and it applies as nothing
            op['wall'] = rng.randint(0, 10 ** 6)
        if self.max_applied is not None and op['valid'] and \
                ts_key(op) <= self.max_applied:
            self.violations.append(('hlc-cause', op['device'], op['seq']))
        if self.own and op['valid'] and self.own[-1]['valid'] and \
                ts_key(op) <= ts_key(self.own[-1]):
            self.violations.append(('hlc-own', op['device'], op['seq']))
        self.next_seq += 1
        self.own.append(op)
        st.apply(op, self.variant)
        st.vv[self.name] = op['seq']
        if op['valid']:
            self.note_applied(op)

    def note_applied(self, op):
        k = ts_key(op)
        if self.max_applied is None or k > self.max_applied:
            self.max_applied = k

    def announce(self, bucket):
        for op in self.own[self.uploaded:]:
            bucket[(op['device'], op['seq'])] = op
        self.uploaded = len(self.own)

    # applying -----------------------------------------------------------
    def fetch(self, bucket, frac):
        for key, op in bucket.items():
            if key[0] != self.name and key[1] > self.state.vv[key[0]] \
                    and self.rng.random() < frac:
                self.inbox[key] = op

    def apply_ready(self, t):
        progress = True
        while progress:
            progress = False
            keys = list(self.inbox)
            self.rng.shuffle(keys)
            for key in keys:
                op = self.inbox[key]
                d, seq = key
                if seq <= self.state.vv[d]:
                    del self.inbox[key]
                    continue
                if seq != self.state.vv[d] + 1:
                    continue
                now = self.now(t)
                if op['valid']:
                    if op['wall'] > now + MAX_DRIFT and \
                            self.variant not in ('skip-advance',
                                                 'cap-advance'):
                        STATS['deferred for drift'] += 1
                        continue  # deferred: clock drift
                    if op['wall'] <= now + MAX_DRIFT or \
                            self.variant == 'cap-advance':
                        self.clock = receive(self.clock, now, op['wall'],
                                             op['counter'], self.variant)
                    if op['wall'] > now + MAX_DRIFT:
                        self.violations.append(('drift', d, seq))
                self.state.apply(op, self.variant)
                self.state.vv[d] = seq
                if op['valid']:
                    self.note_applied(op)
                del self.inbox[key]
                progress = True

    def prune(self):
        vv = self.state.vv
        self.state.tomb = {
            t for t in self.state.tomb
            if t[1] > vv[t[0]] or (t[0] == self.name and t[1] > self.uploaded)}


def snapshot(builder_ops, vv, variant=None):
    """The state of an empty database after exactly the covered operations,
    keeping only uncovered tombstones (Snapshot format 1)."""
    covered = [op for op in builder_ops if op['seq'] <= vv.get(op['device'], 0)]
    s = State()
    for op in sorted(covered, key=lambda o: (o['device'], o['seq'])):
        s.apply(op, variant)
        s.vv[op['device']] = op['seq']
    s.tomb = {t for t in s.tomb if t[1] > vv.get(t[0], 0)}
    largest = max(((o['wall'], o['counter']) for o in covered if o['valid']),
                  default=(0, 0))
    return s, largest


# ---------------------------------------------------------------- runs

def run(seed, variant=None, steps=400):
    rng = random.Random(seed)
    names = ['A', 'B', 'C']
    devs = {n: Device(n, rng.choice([0, 0, 30, 90, 400, -45]), rng, variant,
                      prunes=rng.random() < 0.5) for n in names}
    bucket = {}
    t = 1000
    late = None
    for step in range(steps):
        t += rng.randint(0, 20)
        d = devs[rng.choice(names)]
        r = rng.random()
        if r < 0.45:
            d.write(t, bucket)
        elif r < 0.6:
            d.announce(bucket)
        elif r < 0.9:
            d.fetch(bucket, rng.random())
            d.apply_ready(t)
        elif d.prunes:
            d.prune()
        if late is None and step == steps // 2:
            # a new device joins from a snapshot that A builds at its
            # announced state
            a = devs['A']
            vv = {k: v for k, v in a.state.vv.items()}
            vv['A'] = min(vv.get('A', 0), a.uploaded)
            ops = [o for o in bucket.values()] + a.own
            seen = {}
            for o in ops:
                seen[(o['device'], o['seq'])] = o
            snap, largest = snapshot(list(seen.values()), vv, variant)
            late = Device('D', rng.choice([0, 20]), rng, variant, True)
            late.state = snap
            late.clock = receive(late.clock, late.now(t), largest[0],
                                 largest[1], variant)
            late.max_applied = (largest[0], largest[1], '\xff')
            devs['D'] = late
            names.append('D')
    # quiesce: announce everything, let real time pass, apply everything
    for d in devs.values():
        d.announce(bucket)
    for _ in range(50):
        t += 200
        for d in devs.values():
            d.fetch(bucket, 1.0)
            d.apply_ready(t)
    viol = []
    for d in devs.values():
        viol += d.violations
        if d.inbox:
            viol.append(('no-stuck', d.name, len(d.inbox)))
    ref = reference(list(bucket.values()))
    ref_obs = ref.observable()
    obs = {n: d.state.observable() for n, d in devs.items()}
    if variant is None:
        STATS['runs'] += 1
        STATS['live edge tags'] += len(ref.edge)
        STATS['current data versions'] += len(ref.data)
        STATS['nodes in conflict'] += sum(
            ref.value(n)[0] == 'conflict' for n in NODES)
        STATS['tombstones'] += len(ref.tomb)
        STATS['invalid operations'] += sum(
            not o['valid'] for o in bucket.values())
        STATS['import operations'] += sum(
            o['import'] for o in bucket.values())
        STATS['operations'] += len(bucket)
    if len(set(obs.values())) > 1:
        viol.append(('converge',))
    for n, o in obs.items():
        if o != ref_obs:
            viol.append(('function', n))
            break
    return viol


def ops_of_run(seed):
    captured = {}
    old = Device.announce

    def ann(self, b):
        old(self, b)
        captured.update(b)
    Device.announce = ann
    try:
        run(seed)
    finally:
        Device.announce = old
    return sorted(captured.values(), key=lambda o: (o['device'], o['seq']))


def idempotence(runs):
    kept = pruned = 0
    for seed in range(runs):
        ops = ops_of_run(seed)
        r = random.Random(seed)
        once, twice, after_prune = State(), State(), State()
        for o in ops:
            for s in (once, twice, after_prune):
                s.apply(o)
                s.vv[o['device']] = o['seq']
        for o in r.sample(ops, min(20, len(ops))):
            twice.apply(o)
        vv = after_prune.vv
        after_prune.tomb = {t for t in after_prune.tomb if t[1] > vv[t[0]]}
        for o in r.sample(ops, min(20, len(ops))):
            after_prune.apply(o)
        kept += once.observable() != twice.observable()
        live = lambda s: (s.edge, s.node, s.data)
        pruned += live(once) != live(after_prune)
    print(f'applying again {runs} runs; state changed with tombstones kept: '
          f'{kept}; after pruning covered tombstones: {pruned}')


def main():
    runs = int(sys.argv[1]) if len(sys.argv) > 1 else 300
    variants = [None, 'drop-times', 'skip-advance', 'cap-advance']
    for v in variants:
        counts = defaultdict(int)
        for seed in range(runs):
            for x in set(x[0] for x in run(seed, v)):
                counts[x] += 1
        name = v or 'spec'
        summary = ', '.join(f'{k}: {c}' for k, c in sorted(counts.items()))
        print(f'{name:14} {runs} runs; runs with violations: '
              f'{summary or "none"}')
        if v is None:
            r = STATS['runs']
            print('  per spec run, on average: ' + ', '.join(
                f'{k} {STATS[k] / r:.1f}' for k in sorted(STATS)
                if k != 'runs'))
    idempotence(runs)


if __name__ == '__main__':
    main()
