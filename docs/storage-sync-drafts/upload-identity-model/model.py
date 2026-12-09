#!/usr/bin/env python3
"""Executable model of upload, announcement, crash recovery and device
identity in the storage/sync specification (docs/storage-sync-next/).
Stdlib only. Run: python3 model.py [seconds]  (default budget 240 s).

Sources modelled, as written on 2026-12-09:
  discovery-and-upload.md      Upload, Writing the status, When a status
                               write is refused, Discovery, Missing operations
  copies-and-device-identity.md copy marker, Taking a new identity, the
                               own-remote check, When the remote lacks own ops
  retiring-pausing-and-rejoining.md, devices-and-the-directory.md
                               retirement, statuses, who writes a status
  rebuilding-and-recovery.md   restore (raises heads, writes statuses)

What is modelled
  Databases: dev id, op (own ops by seq, content labels), applied
  ((dev, seq) -> content, the tables; a full-log device's log is this),
  version vector, deferred, next_seq, uploaded_seq, cut_seq, uploaded_key,
  status_etag, the device table (heads), own retirements, full_log. Each
  transaction is NORMAL or FULL (the cut); a power loss rolls the database
  back to the last FULL commit or any later NORMAL commit.
  Copies: a file copy or backup of the persisted state, taken at any point,
  revived later either beside the original (VM clone, new phone with the
  old one still running) or in its place (backup restore; the original is
  gone), with the copy marker catching it or not.
  Bucket: segments (name -> plaintext; names are content-named), statuses
  with ETags and conditional writes (If-Match / If-None-Match), losses of
  segments and statuses, bucket backups copied back with `rclone copy`
  (old objects put back, newer ones kept; a copied-back status keeps its old
  ETag, as R2's MD5 ETag of identical bytes does).
  Engines: generators; each `yield` is a step boundary where anything else
  may happen, including a crash (volatile state lost), a power loss, or a
  lost response (the write happened; the engine sees an error).
  Readers: every database discovers and applies; at the end a fresh joiner
  (empty, no snapshot) discovers too.

Simplifications that could matter
  - No compaction, no snapshots, no keys/encryption (case 1 of a refused
    write, key records), no junk objects, no directory (discovery reads
    every status in the bucket), no blobs, no maintenance flag other than
    the atomic new-identity transaction, no clock drift, no invalid ops.
  - One segment holds at most CAP=2 operations (stands for 4 MiB) and never
    both BLOCK*n and BLOCK*n+1 (BLOCK=4 stands for 16).
  - Discovery reads all statuses in one step; listing and fetching a
    device's segments is one step.
  - A status write that the text leaves open (If-Match on a missing status)
    answers 412; a missing own status is handled like case 3 (junk).
  - A restore (user) is modelled from a full-log database only, literally:
    every device id in its log, heads at the last seq held without a gap.
  - The status plaintext is (head, retired, version vector).

Checked properties (violation kinds)
  announced-conflict   two segments of one device hold different ops at a
                       seq at or below a head ever written for it
  reader-conflict      two readers (or a reader and the owner's announced
                       op) hold different ops under one (device, seq)
  renumbered-announced a new identity renumbers an op that is already
                       announced or applied under the old id
  head-lowered         a status write (not a copy-back) lowers a head
  live-after-retired   a database writes a live status under an id it has
                       read as retired
  crash-new-identity   (crash-only campaign) a new identity without copies
  stuck-gap-owner      after every engine restarted, a reader waits at a
                       gap that the live owner of that id holds
  not-converged        after quiescence, readers differ
  lost                 an op held by a live database is not in the remote
                       after quiescence, rejoin and a restore
  unspecified          the model reached a case the text does not cover
The crash-only cost claim is checked by counting writes (segment and
status PUTs) in the targeted scenarios, against a run without the crash.
Variants: LOST_TRIGGER '<=' (text) or '<' (open question
lost-operations-trigger); RENUMBER_FROM 'uploaded_seq' (text) or 'confirmed'
(not in the spec: renumber only above the ops the remote holds identically).
"""

import copy
import hashlib
import random
import sys
import time
from dataclasses import dataclass, field

CAP = 2
BLOCK = 4
MAX_DBS = 3
MAX_OPS = 5          # per database lineage, to bound runs
START = time.monotonic()
BUDGET = float(sys.argv[1]) if len(sys.argv) > 1 else 240.0


@dataclass(frozen=True)
class Seg:
    dev: str
    start: int
    end: int
    ops: tuple  # contents, seq start..end

    @property
    def name(self):
        tag = hashlib.sha1(repr((self.dev, self.start, self.end,
                                 self.ops)).encode()).hexdigest()[:4]
        return f"{self.dev}/{self.end:03d}-{self.start:03d}-{tag}"

    def items(self):
        return zip(range(self.start, self.end + 1), self.ops)


@dataclass(frozen=True)
class Status:
    head: int
    retired: object  # None or retiring device
    vv: tuple
    by: str = ""     # writer, for traces only (not compared)

    def plain(self):
        return (self.head, self.retired, self.vv)


PERSIST = ["dev", "op", "applied", "vv", "deferred", "next_seq",
           "uploaded_seq", "cut_seq", "uploaded_key", "status_etag",
           "heads", "retired_ids", "full_log", "old_ids", "retire_old"]


class DB:
    def __init__(self, name, dev, full_log):
        self.name = name
        self.dev = dev
        self.op = {}
        self.applied = {}
        self.vv = {}
        self.deferred = {}
        self.next_seq = 1
        self.uploaded_seq = 0
        self.cut_seq = 0
        self.uploaded_key = None
        self.status_etag = None
        self.heads = {}
        self.retired_ids = set()
        self.full_log = full_log
        self.old_ids = []
        self.retire_old = []       # persisted only under a variant
        # environment / volatile
        self.alive = True
        self.marker_ok = True
        self.task = None
        self.side = []
        self.lose_next = False
        self.want_retire = None
        self.last_plain = None
        self.durable = self.snap()
        self.since = []

    def snap(self):
        return {k: copy.deepcopy(getattr(self, k)) for k in PERSIST}

    def load(self, s):
        for k, v in s.items():
            setattr(self, k, copy.deepcopy(v))

    def commit(self, full=False):
        if full:
            self.durable = self.snap()
            self.since = []
        else:
            self.since.append(self.snap())

    def make_status(self, head, retired=None):
        return Status(head, retired, tuple(sorted(self.vv.items())), self.name)


class Violation(Exception):
    pass


class World:
    def __init__(self, cfg, trace=False):
        self.cfg = cfg
        self.segs = {}
        self.status = {}          # dev -> (Status, etag)
        self.etag_n = 0
        self.dev_n = 0
        self.content_n = 0
        self.dbs = []
        self.snaps = []           # (db name, persisted state)
        self.bbackups = []
        self.maxhead = {}
        self.G = {}               # (dev, seq) -> content applied/announced
        self.violations = {}
        self.notes = []
        self.trace = [] if trace else None
        self.req = {}
        self.puts = {}
        self.newids = 0
        self.lost_segs = []
        self.copies_made = 0
        self.rolled_back = set()

    # ---- bookkeeping
    def log(self, msg):
        if self.trace is not None:
            self.trace.append(msg)

    def violate(self, kind, msg):
        if kind not in self.violations:
            self.violations[kind] = msg
            self.log(f"  !! {kind}: {msg}")

    def count(self, db, put=False):
        self.req[db.name] = self.req.get(db.name, 0) + 1
        if put:
            self.puts[db.name] = self.puts.get(db.name, 0) + 1

    def fresh_dev(self, base):
        self.dev_n += 1
        return f"{base[0].upper()}{self.dev_n}"

    def fresh_content(self):
        self.content_n += 1
        return f"x{self.content_n}"

    def new_etag(self):
        self.etag_n += 1
        return f"e{self.etag_n}"

    def register(self, dev, seq, content, who):
        k = (dev, seq)
        if k in self.G and self.G[k] != content:
            self.violate("reader-conflict",
                         f"({dev},{seq}) is {self.G[k]} for some and "
                         f"{content} for {who}")
        self.G.setdefault(k, content)

    # ---- bucket requests
    def put_seg(self, db, seg):
        self.count(db, True)
        self.segs[seg.name] = seg
        self.check_announced(seg.dev)
        self.log(f"  {db.name}: PUT {seg.name} {list(seg.ops)}")
        if db.lose_next:
            db.lose_next = False
            self.log(f"  {db.name}: response lost")
            return "error"
        return "ok"

    def get_status(self, db, dev):
        self.count(db)
        return self.status.get(dev)

    def put_status(self, db, dev, st, if_match):
        """if_match None means If-None-Match: *."""
        self.count(db, True)
        cur = self.status.get(dev)
        if if_match is None:
            ok = cur is None
        else:
            ok = cur is not None and cur[1] == if_match
        if not ok:
            self.log(f"  {db.name}: PUT status {dev} head {st.head} "
                     f"retired={st.retired} -> 412")
            return ("412",)
        if (st.retired is None and dev in db.retired_ids):
            self.violate("live-after-retired",
                         f"{db.name} wrote a live status for {dev}")
        if cur is not None and st.head < cur[0].head:
            self.violate("head-lowered",
                         f"{db.name} lowered {dev}'s head {cur[0].head} -> "
                         f"{st.head}")
        if cur is not None and cur[0].retired and not st.retired:
            self.violate("live-after-retired",
                         f"{db.name} made retired {dev} live again")
        e = self.new_etag()
        self.status[dev] = (st, e)
        self.maxhead[dev] = max(self.maxhead.get(dev, 0), st.head)
        self.check_announced(dev)
        self.log(f"  {db.name}: PUT status {dev} head {st.head} "
                 f"retired={st.retired} -> ok {e}")
        if db.lose_next:
            db.lose_next = False
            self.log(f"  {db.name}: response lost")
            return ("error",)
        return ("ok", e)

    def list_segs(self, db, dev, after):
        self.count(db)
        return sorted((s for s in self.segs.values()
                       if s.dev == dev and s.end > after),
                      key=lambda s: s.name)

    def check_announced(self, dev):
        h = self.status[dev][0].head if dev in self.status else 0
        h = max(h, self.maxhead.get(dev, 0))
        seen = {}
        for s in self.segs.values():
            if s.dev != dev:
                continue
            for q, c in s.items():
                if q <= h:
                    if q in seen and seen[q] != c:
                        self.violate("announced-conflict",
                                     f"segments of {dev} hold {seen[q]} and "
                                     f"{c} at seq {q} (head {h})")
                    seen.setdefault(q, c)

    # ---- database transactions
    def commit_op(self, db):
        if db.next_seq > MAX_OPS + 2:
            return
        c = self.fresh_content()
        s = db.next_seq
        db.op[s] = c
        db.applied[(db.dev, s)] = c
        db.vv[db.dev] = s
        db.next_seq += 1
        db.commit()
        self.log(f"  {db.name}: commit ({db.dev},{s})={c}")

    def cut(self, db):
        if db.next_seq - 1 > max(db.uploaded_seq, db.cut_seq):
            db.cut_seq = db.next_seq - 1
            db.commit(full=True)
            self.log(f"  {db.name}: cut_seq={db.cut_seq} (FULL)")

    def record_uploaded(self, db, upto, etag, key):
        if upto > db.uploaded_seq:
            for s in range(db.uploaded_seq + 1, upto + 1):
                self.register(db.dev, s, db.op[s], db.name + " (own)")
        db.uploaded_seq = max(db.uploaded_seq, upto)
        db.cut_seq = max(db.cut_seq, db.uploaded_seq)
        if key is not None:
            db.uploaded_key = key
        db.status_etag = etag
        if not db.full_log:
            for s in [s for s in db.op if s <= db.uploaded_seq]:
                del db.op[s]
        db.commit()
        self.log(f"  {db.name}: record uploaded_seq={db.uploaded_seq} "
                 f"etag={etag}")

    def announced_content(self, dev, seq):
        """The op the bucket announces at (dev, seq), if any."""
        st = self.status.get(dev)
        if st is None or st[0].head < seq:
            return None
        for s in self.segs.values():
            if s.dev == dev and s.start <= seq <= s.end:
                return s.ops[seq - s.start]
        return None

    def new_identity(self, db, reason, confirmed=None):
        old = db.dev
        base = db.uploaded_seq
        if self.cfg.get("renumber_from") == "confirmed" and confirmed:
            base = max(base, confirmed)
            for s in range(db.uploaded_seq + 1, base + 1):
                self.register(old, s, db.op[s], db.name + " (own)")
        renum = sorted(s for s in db.op if s > base)
        for s in renum:
            c = db.op[s]
            if (self.G.get((old, s)) == c
                    or self.announced_content(old, s) == c):
                self.violate("renumbered-announced",
                             f"{db.name} renumbers ({old},{s})={c}, already "
                             f"announced/applied ({reason})")
        new = self.fresh_dev(old)
        newop = {}
        for i, s in enumerate(renum, 1):
            c = db.op[s]
            newop[i] = c
            db.applied.pop((old, s), None)
            db.applied[(new, i)] = c
        db.op = newop
        db.vv[new] = len(renum)
        if len(renum) == 0:
            del db.vv[new]
        db.vv[old] = base
        db.next_seq = len(renum) + 1
        db.uploaded_seq = 0
        db.cut_seq = 0
        db.uploaded_key = None
        db.status_etag = None
        db.old_ids.append(old)
        db.dev = new
        db.commit()
        self.newids += 1
        self.log(f"  {db.name}: NEW IDENTITY {old} -> {new} ({reason}); "
                 f"renumbered {renum}; vv[{old}]={base}")
        return old

    # ---- segment cutting
    def make_seg(self, db, a, b):
        end = min(b, a + CAP - 1)
        for m in range(a, end):
            if m % BLOCK == 0:
                end = m
                break
        return Seg(db.dev, a, end, tuple(db.op[s] for s in range(a, end + 1)))

    # ---- engine pieces (generators)
    def engine(self, db):
        if not db.marker_ok:
            self.new_identity(db, "copy marker mismatch")
            db.marker_ok = True
            yield "marker"
        for old, head in list(db.retire_old):
            db.side.append(self.retire_task(db, old, own_old=True))
        if db.dev in db.retired_ids:
            # retiring-pausing-and-rejoining.md:36-39: learns it at start
            st = self.get_status(db, db.dev)
            yield "read own status (retired)"
            if st is not None and st[0].retired:
                yield from self.become_retired(db, st)
        while True:
            if db.dev in db.retired_ids:
                yield "retired-idle"
                continue
            st = self.get_status(db, db.dev)
            yield "read own status"
            r = yield from self.handle_own(db, st, "start")
            if r == "ok":
                break
            yield "retry check"
        self.log(f"  {db.name}: own-remote check passed")
        while True:
            if db.dev in db.retired_ids:
                yield "retired-idle"
                continue
            if db.want_retire is not None:
                yield from self.retire_self(db, db.want_retire)
                db.want_retire = None
            elif db.cut_seq > db.uploaded_seq:
                yield from self.upload(db)
            else:
                yield from self.discovery(db)
                yield from self.refresh(db)
            yield "loop"

    def judge(self, db, segs):
        u = db.uploaded_seq
        for seg in segs:
            if seg.name == db.uploaded_key:
                continue
            for s, c in seg.items():
                if s in db.op:
                    if db.op[s] != c:
                        if s <= u:
                            self.violate("unspecified",
                                         f"{db.name}: own segment differs "
                                         f"below uploaded_seq at {s}")
                        return "copy", u
                elif s > u:
                    return "copy", u
        covered = {s for seg in segs for s, _ in seg.items()}
        conf = u
        while conf + 1 in covered:
            conf += 1
        return "ok", conf

    def confirmed_prefix(self, db, segs):
        """End of the ops above uploaded_seq that the remote holds
        identically, without a gap (for the RENUMBER_FROM variant)."""
        held = {}
        for seg in segs:
            for s, c in seg.items():
                held.setdefault(s, set()).add(c)
        c = db.uploaded_seq
        while c + 1 in db.op and db.op[c + 1] in held.get(c + 1, ()):
            c += 1
        return c

    def lost_check(self, db, segs):
        u = db.uploaded_seq
        if u == 0:
            return []
        covered = {s for seg in segs for s, _ in seg.items()}
        if not db.full_log and any(seg.end >= u for seg in segs):
            return []
        return [s for s in range(1, u + 1) if s not in covered]

    def handle_own(self, db, st, mode):
        """The own-remote check (mode 'start') or the cases of a refused
        write (mode 'refused'). st: (Status, etag) or None."""
        for _ in range(4):
            if st is not None and st[0].retired:
                yield from self.become_retired(db, st)
                return "retired"
            if db.dev in db.retired_ids:
                return "retired"
            if mode == "refused" and st is None:
                self.notes.append("own status missing: handled as case 3")
            case4 = st is not None and st[0].head > db.uploaded_seq
            full = mode == "start" or case4
            after = 0 if db.full_log else max(db.uploaded_seq - 1, 0)
            segs = self.list_segs(db, db.dev, after)
            yield "list own"
            conf = db.uploaded_seq
            if full:
                verdict, conf = self.judge(db, segs)
                if verdict == "copy":
                    self.new_identity(db, f"own-remote check ({mode})",
                                      self.confirmed_prefix(db, segs))
                    yield "new identity"
                    return "newid"
            do_lost = True
            if (mode == "refused" and not case4 and st is not None
                    and self.cfg.get("lost_trigger") == "<"
                    and st[0].head == db.uploaded_seq):
                do_lost = False
            missing = self.lost_check(db, segs) if do_lost else []
            if missing:
                if all(s in db.op for s in missing):
                    yield from self.upload_history(db, missing)
                    self.log(f"  {db.name}: remote repaired {missing}")
                else:
                    old_head = st[0].head if st is not None else None
                    old = self.new_identity(db, f"lost own ops {missing}")
                    yield "new identity"
                    if old_head is not None:
                        if self.cfg.get("retire_old") == "persistent":
                            db.retire_old.append((old, old_head))
                            db.commit()
                        db.side.append(self.retire_task(db, old,
                                                        own_old=True))
                    return "newid"
            new_st = db.make_status(conf)
            key = None
            for seg in segs:
                if seg.end == conf:
                    key = seg.name
            if st is not None and st[0].plain() == new_st.plain():
                res = ("ok", st[1])
            else:
                res = self.put_status(db, db.dev, new_st,
                                      st[1] if st is not None else None)
                yield "write own status"
            if res[0] == "ok":
                db.last_plain = new_st.plain()
                self.record_uploaded(db, conf, res[1], key)
                yield "record"
                return "ok"
            if res[0] == "error":
                return "error"
            st = self.get_status(db, db.dev)
            yield "re-read own status"
            mode = "refused"
        return "error"

    def upload_history(self, db, seqs):
        seqs = sorted(seqs)
        i = 0
        while i < len(seqs):
            a = seqs[i]
            b = a
            while i + 1 < len(seqs) and seqs[i + 1] == b + 1:
                i += 1
                b += 1
            i += 1
            s = a
            while s <= b:
                seg = self.make_seg(db, s, b)
                self.put_seg(db, seg)
                yield "upload history"
                s = seg.end + 1

    def become_retired(self, db, st):
        db.retired_ids.add(db.dev)
        db.commit()
        self.log(f"  {db.name}: own id {db.dev} is retired (head "
                 f"{st[0].head})")
        segs = self.list_segs(db, db.dev, 0)
        yield "list own (retired)"
        covered = {s for seg in segs for s, _ in seg.items()}
        missing = [s for s in sorted(db.op) if s <= st[0].head
                   and s not in covered]
        if missing:
            yield from self.upload_history(db, missing)

    def upload(self, db):
        dev, cut = db.dev, db.cut_seq
        pos = db.uploaded_seq
        last = None
        while pos < cut:
            seg = self.make_seg(db, pos + 1, cut)
            r = self.put_seg(db, seg)
            yield "upload"
            if r == "error":
                return
            last = seg.name
            pos = seg.end
        new_st = db.make_status(cut)
        res = self.put_status(db, dev, new_st, db.status_etag)
        yield "announce"
        if res[0] == "ok":
            db.last_plain = new_st.plain()
            self.record_uploaded(db, cut, res[1], last)
            yield "record"
        elif res[0] == "412":
            st = self.get_status(db, dev)
            yield "read own status after 412"
            yield from self.handle_own(db, st, "refused")

    def refresh(self, db):
        if db.dev in db.retired_ids:
            return
        new_st = db.make_status(db.uploaded_seq)
        if new_st.plain() == db.last_plain:
            return
        res = self.put_status(db, db.dev, new_st, db.status_etag)
        yield "refresh status"
        if res[0] == "ok":
            db.last_plain = new_st.plain()
            db.status_etag = res[1]
            db.commit()
        elif res[0] == "412":
            st = self.get_status(db, db.dev)
            yield "read own status after 412"
            yield from self.handle_own(db, st, "refused")

    def discovery(self, db):
        self.count(db)
        sts = dict(self.status)
        yield "read statuses"
        own = sts.get(db.dev)
        if (own[1] if own else None) != db.status_etag:
            r = yield from self.handle_own(db, own, "refused")
            if r != "ok":
                return
        for d, (st, _e) in sorted(sts.items()):
            if d != db.dev:
                db.heads[d] = st.head
        for d in sorted(db.heads):
            if d == db.dev:
                continue
            h, v = db.heads[d], db.vv.get(d, 0)
            if h <= v:
                continue
            segs = self.list_segs(db, d, v)
            for seg in segs:
                if seg.end > h:
                    continue
                for s, c in seg.items():
                    self.receive(db, d, s, c, h)
            db.commit()
            yield f"apply {d}"

    def receive(self, db, d, s, c, h):
        v = db.vv.get(d, 0)
        if s <= v:
            if db.applied.get((d, s)) not in (None, c):
                self.violate("reader-conflict",
                             f"{db.name} meets two ops at ({d},{s}): "
                             f"{db.applied[(d, s)]} and {c}")
            db.deferred.pop((d, s), None)
            return
        if s > v + 1:
            db.deferred.setdefault((d, s), c)
            return
        self.apply(db, d, s, c)
        while (d, db.vv[d] + 1) in db.deferred and db.vv[d] + 1 <= h:
            q = db.vv[d] + 1
            self.apply(db, d, q, db.deferred.pop((d, q)))

    def apply(self, db, d, s, c):
        db.applied[(d, s)] = c
        db.vv[d] = s
        self.register(d, s, c, db.name)

    def retire_task(self, db, target, own_old=False):
        for _ in range(5):
            st = self.get_status(db, target)
            yield f"read status {target} to retire"
            if st is None or st[0].retired:
                break
            new = Status(st[0].head, db.dev, st[0].vv, db.name)
            r = self.put_status(db, target, new, st[1])
            yield f"retire {target}"
            if r[0] == "ok":
                break
        db.retire_old = [x for x in db.retire_old if x[0] != target]
        if own_old:
            db.commit()

    def retire_self(self, db, force):
        if not force and not (db.cut_seq == db.uploaded_seq
                              == db.next_seq - 1):
            return
        r = self.put_status(db, db.dev, db.make_status(db.uploaded_seq,
                                                      db.dev),
                            db.status_etag)
        yield "retire self"
        if r[0] == "ok":
            db.retired_ids.add(db.dev)
            db.commit()

    # ---- user restore from a full-log database
    def restore(self, db):
        if not db.full_log or not db.alive:
            return
        db.commit(full=True)
        log = dict(db.applied)
        for (d, s), c in log.items():
            for seg in self.segs.values():
                if seg.dev == d and seg.start <= s <= seg.end \
                        and seg.ops[s - seg.start] != c:
                    self.log(f"  {db.name}: restore refused at ({d},{s})")
                    return
        devs = sorted({d for d, _ in log})
        for d in devs:
            covered = {s for seg in self.segs.values() if seg.dev == d
                       for s, _ in seg.items()}
            mine = sorted(s for (dd, s) in log if dd == d)
            run = [s for s in mine if s not in covered]
            for s in run:
                self.put_seg(db, Seg(d, s, s, (log[(d, s)],)))
            h = 0
            while (d, h + 1) in log:
                h += 1
            cur = self.status.get(d)
            if cur is None:
                ret = d if d in db.retired_ids else None
                self.put_status(db, d, Status(h, ret, (), "restore"), None)
            elif cur[0].head < h:
                self.put_status(db, d, Status(h, cur[0].retired, cur[0].vv,
                                              "restore"), cur[1])
        self.log(f"  {db.name}: restore done")


# --------------------------------------------------------------------------
# Events and runs

def live(w):
    return [d for d in w.dbs if d.alive]


def tasks(w):
    out = []
    for d in live(w):
        if d.task is None:
            d.task = w.engine(d)
        out.append((d, "engine"))
        for i in range(len(d.side)):
            out.append((d, i))
    return out


def step(w, db, which):
    gen = db.task if which == "engine" else db.side[which]
    try:
        label = next(gen)
        if w.trace is not None and not (label in ("loop", "retired-idle",
                                                   "read statuses")
                                         or label.startswith("apply ")):
            w.log(f"  {db.name}: [{label}]")
    except StopIteration:
        if which == "engine":
            db.task = None
        else:
            db.side.pop(which)


def crash(db):
    db.task = None
    db.side = []
    db.want_retire = None
    db.last_plain = None


def apply_event(w, ev):
    k = ev[0]
    L = live(w)
    if not L:
        return
    pick = lambda i: L[i % len(L)]
    if k == "step":
        T = tasks(w)
        d, which = T[ev[1] % len(T)]
        step(w, d, which)
        return
    w.log(f"{ev}")
    if k == "commit":
        w.commit_op(pick(ev[1]))
    elif k == "cut":
        w.cut(pick(ev[1]))
    elif k == "crash":
        crash(pick(ev[1]))
    elif k == "lose_resp":
        pick(ev[1]).lose_next = True
    elif k == "power":
        d = pick(ev[1])
        opts = [d.durable] + d.since
        before = set(d.applied.values())
        d.load(opts[ev[2] % len(opts)])
        d.since = d.since[:ev[2] % len(opts)]
        w.rolled_back |= before - set(d.applied.values())
        crash(d)
    elif k == "snapdb":
        d = pick(ev[1])
        w.snaps.append((d.name, d.snap(), d.full_log))
    elif k == "revive":
        if not w.snaps or len(L) >= MAX_DBS and ev[2] == "clone":
            return
        name, s, fl = w.snaps[ev[1] % len(w.snaps)]
        if ev[2] == "replace":
            for d in w.dbs:
                if d.name == name and d.alive:
                    d.alive = False
        k = sum(1 for d in w.dbs if d.name.startswith(name + "'"))
        n = DB(name + "'" + (str(k + 1) if k else ""), s["dev"], fl)
        n.load(s)
        n.durable = n.snap()
        n.marker_ok = not ev[3]
        w.dbs.append(n)
        w.copies_made += 1
        w.log(f"  revived {n.name} from {name} ({ev[2]}, marker "
              f"{'catches' if ev[3] else 'misses'})")
    elif k == "lose_seg":
        if w.segs:
            nm = sorted(w.segs)[ev[1] % len(w.segs)]
            w.lost_segs.append(w.segs.pop(nm))
            w.log(f"  bucket lost {nm}")
    elif k == "lose_status":
        if w.status:
            dv = sorted(w.status)[ev[1] % len(w.status)]
            del w.status[dv]
            w.log(f"  bucket lost status {dv}")
    elif k == "backup_bucket":
        w.bbackups.append((dict(w.segs), dict(w.status)))
    elif k == "copyback":
        if w.bbackups:
            segs, sts = w.bbackups[ev[1] % len(w.bbackups)]
            w.segs.update(segs)
            w.status.update(sts)
            w.log(f"  bucket copy-back of backup {ev[1] % len(w.bbackups)}")
    elif k == "retire_other":
        d = pick(ev[1])
        targets = sorted(w.status)
        if targets:
            d.side.append(w.retire_task(d, targets[ev[2] % len(targets)]))
    elif k == "retire_self":
        d = pick(ev[1])
        d.want_retire = ev[2]
    elif k == "rejoin":
        d = pick(ev[1])
        if d.dev in d.retired_ids:
            w.new_identity(d, "rejoin")
            crash(d)
    elif k == "restore":
        w.restore(pick(ev[1]))


def initial(cfg, trace=False):
    w = World(cfg, trace)
    w.dbs.append(DB("A", "A", False))
    w.dbs.append(DB("B", "B", True))
    return w


def settle(w, rounds=60):
    for _ in range(rounds):
        for d in live(w):
            for _ in range(12):
                if d.task is None:
                    d.task = w.engine(d)
                step(w, d, "engine")
                while d.side:
                    step(w, d, 0)


def holder_of(w, dev, seq):
    for d in live(w):
        if d.dev == dev and seq in d.op:
            return d
    return None


def end_checks(w, phases=True):
    """Quiescence: no more faults. A: engines run on; B: every engine
    restarts; C: retired live databases rejoin; D: a restore from each live
    full-log database. Properties are judged after B and after D."""
    for d in w.dbs:
        d.lose_next = False
    for d in live(w):
        w.cut(d)
    settle(w)
    # stuck gaps after A
    for d in live(w):
        crash(d)
    for d in live(w):
        w.cut(d)
    settle(w)
    for d in live(w):
        if d.dev in d.retired_ids:
            continue   # a retired engine does not discover
        for dev, h in d.heads.items():
            v = d.vv.get(dev, 0)
            if dev != d.dev and h > v and holder_of(w, dev, v + 1):
                w.violate("stuck-gap-owner",
                          f"{d.name} waits at ({dev},{v + 1}) under head "
                          f"{h}; live {holder_of(w, dev, v + 1).name} "
                          f"holds it")
    if not phases:
        return
    for d in live(w):
        if d.dev in d.retired_ids:
            w.new_identity(d, "rejoin (end)")
            crash(d)
            w.cut(d)
    settle(w)
    conv = convergence(w)
    for d in live(w):
        w.restore(d)
    settle(w)
    conv2 = convergence(w)
    if conv2:
        w.violate("not-converged", conv2)
    elif conv:
        w.notes.append("converged only after a user restore: " + conv)
    lost(w)


def joiner(w):
    j = DB("J", "J", True)
    for _ in range(4):
        for d, (st, _e) in sorted(w.status.items()):
            j.heads[d] = st.head
        for d in sorted(j.heads):
            h, v = j.heads[d], j.vv.get(d, 0)
            for seg in w.list_segs(j, d, v):
                if seg.end <= h:
                    for s, c in seg.items():
                        w.receive(j, d, s, c, h)
    return j


def convergence(w):
    readers = live(w) + [joiner(w)]
    views = {}
    for r in readers:
        own = set(r.old_ids) | {r.dev}
        views[r.name] = {k: c for k, c in r.applied.items()}
    allk = set().union(*[set(v) for v in views.values()])
    diffs = []
    for k in sorted(allk):
        vals = {n: v.get(k) for n, v in views.items()}
        if len(set(vals.values())) > 1:
            diffs.append(f"{k}: " + ", ".join(f"{n}={c}" for n, c in
                                               sorted(vals.items())))
    return "; ".join(diffs[:4]) if diffs else ""


def lost(w):
    j = joiner(w)
    have = set(j.applied.values())
    for d in live(w):
        for k, c in d.applied.items():
            if c not in have:
                st = w.status.get(k[0])
                w.violate("lost", f"{c} at {k} is held by {d.name} but no "
                          f"reader can get it (status head "
                          f"{st[0].head if st else None}, retired "
                          f"{st[0].retired if st else None})")


def dup_note(w):
    for d in live(w):
        cs = {}
        for k, c in d.applied.items():
            cs.setdefault(c, []).append(k)
        for c, ks in cs.items():
            if len(ks) > 1:
                w.notes.append(f"{c} applied under {sorted(ks)} by {d.name}")


def run(events, cfg, trace=False, phases=True, crash_only=False):
    w = initial(cfg, trace)
    for ev in events:
        apply_event(w, ev)
    end_checks(w, phases)
    dup_note(w)
    if crash_only:
        if w.newids:
            w.violate("crash-new-identity",
                      f"{w.newids} new identities without any copy")
    return w


# --------------------------------------------------------------------------
# Random search with shrinking

FULL_KINDS = [("step", 40), ("commit", 8), ("cut", 6), ("crash", 4),
              ("lose_resp", 3), ("power", 2), ("snapdb", 2), ("revive", 2),
              ("lose_seg", 2), ("lose_status", 1), ("backup_bucket", 1),
              ("copyback", 1), ("retire_other", 1), ("retire_self", 1),
              ("rejoin", 1)]
CRASH_KINDS = [("step", 40), ("commit", 8), ("cut", 6), ("crash", 5),
               ("lose_resp", 4), ("power", 2)]


def gen_events(rng, kinds, n):
    names = [k for k, _ in kinds]
    weights = [wt for _, wt in kinds]
    out = []
    for _ in range(n):
        k = rng.choices(names, weights)[0]
        i = rng.randrange(6)
        if k == "power":
            out.append((k, i, rng.randrange(4)))
        elif k == "revive":
            out.append((k, i, rng.choice(["clone", "replace"]),
                        rng.random() < 0.5))
        elif k == "retire_other":
            out.append((k, i, rng.randrange(4)))
        elif k == "retire_self":
            out.append((k, i, rng.random() < 0.5))
        elif k == "step":
            out.append((k, rng.randrange(8)))
        else:
            out.append((k, i))
    return out


def shrink(events, kind, cfg, crash_only, deadline):
    def bad(evs):
        try:
            w = run(evs, cfg, crash_only=crash_only)
        except Exception:
            return False
        return kind in w.violations
    cur = list(events)
    chunk = max(1, len(cur) // 2)
    while chunk >= 1 and time.monotonic() < deadline:
        i = 0
        changed = False
        while i < len(cur) and time.monotonic() < deadline:
            cand = cur[:i] + cur[i + chunk:]
            if bad(cand):
                cur = cand
                changed = True
            else:
                i += chunk
        if not changed:
            chunk //= 2
    return cur


def campaign(title, kinds, cfg, seconds, crash_only=False, seed=1):
    print(f"\n######## {title}  cfg={cfg}")
    rng = random.Random(seed)
    found = {}
    runs = 0
    t_end = time.monotonic() + seconds * 0.6
    while time.monotonic() < t_end:
        evs = gen_events(rng, kinds, rng.randrange(10, 60))
        runs += 1
        try:
            w = run(evs, cfg, crash_only=crash_only)
        except Exception as e:  # a model bug, report it
            found.setdefault("model-error", (evs, repr(e)))
            continue
        for kd, msg in w.violations.items():
            if kd not in found or len(evs) < len(found[kd][0]):
                found[kd] = (evs, msg)
    print(f"   random runs: {runs}")
    if not found:
        print("   no violation found")
    deadline_all = time.monotonic() + seconds * 0.4
    for kd in sorted(found):
        evs, msg = found[kd]
        if kd == "model-error":
            print(f"   MODEL ERROR {msg} on {evs}")
            continue
        per = (deadline_all - time.monotonic()) / max(1, len(found))
        small = shrink(evs, kd, cfg, crash_only, time.monotonic() + per)
        w = run(small, cfg, trace=True, crash_only=crash_only)
        print(f"\n== {kd}: {w.violations.get(kd, msg)}")
        print(f"   minimal events ({len(small)} after shrinking "
              f"{len(evs)}): {[e for e in small if e[0] != 'step']} "
              f"+ {sum(1 for e in small if e[0] == 'step')} engine steps")
        for line in w.trace[:120]:
            print("   " + line)
        if len(w.trace) > 120:
            print(f"   ... {len(w.trace) - 120} more trace lines")
    return found


# --------------------------------------------------------------------------
# Targeted scenarios for the text's own claims

def run_engine_until(w, db, pred, limit=200):
    for _ in range(limit):
        if pred():
            return True
        if db.task is None:
            db.task = w.engine(db)
        step(w, db, "engine")
    return pred()


def scenario_41_46(crash_after):
    """discovery-and-upload.md line 83: seqs 41..46 in six segments, crash
    after `crash_after` segment uploads. CAP=1 here."""
    global CAP, MAX_OPS
    old_cap, old_max = CAP, MAX_OPS
    CAP, MAX_OPS = 1, 60
    try:
        w = World({}, trace=True)
        a = DB("A", "A", False)
        w.dbs.append(a)
        for _ in range(40):
            w.commit_op(a)
        w.cut(a)
        run_engine_until(w, a, lambda: a.uploaded_seq == 40)
        base = w.puts.get("A", 0)
        for _ in range(6):
            w.commit_op(a)
        w.cut(a)
        uploads = 0
        while uploads < crash_after:
            n = len(w.segs)
            step(w, a, "engine")
            if len(w.segs) > n:
                uploads += 1
        crash(a)
        heads = []
        run_engine_until(w, a, lambda: a.uploaded_seq > 40 or False)
        heads.append(w.status["A"][0].head)
        run_engine_until(w, a, lambda: a.uploaded_seq == 46)
        return {"head after restart": heads[0],
                "final uploaded_seq": a.uploaded_seq,
                "writes (from cut)": w.puts["A"] - base,
                "new ids": w.newids,
                "violations": w.violations}
    finally:
        CAP, MAX_OPS = old_cap, old_max


def scenario_crash_points():
    """Crash (or lose the response) at every step boundary of one cut,
    alone; check that only requests repeat."""
    results = []
    for point in range(0, 12):
        for mode in ("crash", "lose_resp"):
            w = World({})
            a = DB("A", "A", False)
            b = DB("B", "B", True)
            w.dbs += [a, b]
            settle(w, 3)
            for _ in range(3):
                w.commit_op(a)
            w.cut(a)
            base = w.puts.get("A", 0)
            for i in range(point):
                if mode == "lose_resp" and i == point - 1:
                    a.lose_next = True
                step(w, a, "engine")
            if mode == "crash":
                crash(a)
            end_checks(w, phases=False)
            results.append((point, mode, w.puts["A"] - base, w.newids,
                            a.uploaded_seq, sorted(w.violations)))
    return results


def scenario_events(title, evs, cfg=None, phases=True):
    w = run(evs, cfg or {}, trace=True, phases=phases)
    print(f"\n== scenario: {title}")
    for line in w.trace:
        if not line.endswith("[loop]"):
            print("   " + line)
    print(f"   violations: {w.violations if w.violations else 'none'}")
    print(f"   new identities: {w.newids}")
    for n in sorted(set(w.notes))[:6]:
        print(f"   note: {n}")
    return w


S = ("step", 0)   # engine of the first live database (A)
SB = ("step", 1)  # its next task (usually B's engine)


def steps(n, i=0):
    return [("step", i)] * n


SCENARIOS = {
    "retirement race, R's write wins (retiring line 29)": (
        steps(6) + steps(6, 1) + [("commit", 0), ("cut", 0)] + steps(1)
        + [("retire_other", 1, 0)] + steps(1, 2) + steps(3) + steps(6, 2)),
    "crash between announcement and recording, segment lost meanwhile": (
        steps(6) + steps(6, 1) + [("commit", 0), ("cut", 0)] + steps(1)
        + [("lose_seg", 0)] + steps(1) + [("crash", 0)] + steps(4)),
    "retirement race, retirer's write wins (retiring line 30)": (
        steps(6) + steps(6, 1) + [("commit", 0), ("cut", 0)] + steps(1)
        + [("retire_other", 1, 0)] + steps(2, 2) + steps(8)),
    "lost response, then retired by another (OPEN retired-head-mismatch)": (
        steps(6) + steps(6, 1) + [("commit", 0), ("cut", 0)] + steps(1)
        + [("lose_resp", 0)] + steps(1) + [("retire_other", 1, 0)]
        + steps(2, 2) + steps(10) + [("rejoin", 0)] + steps(10)),
    "backup restored on a new phone after the original announced": (
        steps(6) + steps(6, 1) + [("commit", 0), ("snapdb", 0), ("cut", 0)]
        + steps(4) + [("revive", 0, "replace", True)] + steps(10, 1)),
    "VM clone (marker misses), both upload a different seq 2": (
        steps(6) + steps(6, 1) + [("commit", 0), ("cut", 0)] + steps(4)
        + [("snapdb", 0), ("revive", 0, "clone", False), ("commit", 0),
           ("commit", 2), ("cut", 0), ("cut", 2)] + steps(4, 2) + steps(1)
        + steps(1, 2) + steps(1)),
}


def scenario_clone_race():
    """Two databases with one id (marker missed, e.g. a VM clone), both at
    uploaded_seq 1, each commits a different seq 2 and uploads it; then
    each order of their announcements."""
    out = []
    for first in (0, 1):
        w = World({})
        a = DB("A", "A", False)
        b = DB("B", "B", True)
        w.dbs += [a, b]
        settle(w, 3)
        w.commit_op(a); w.cut(a)
        run_engine_until(w, a, lambda: a.uploaded_seq == 1)
        a2 = DB("A'", "A", False)
        a2.load(a.snap())
        crash(a)
        w.dbs.append(a2)
        run_engine_until(w, a2, lambda: a2.task is not None and False, 6)
        w.commit_op(a); w.cut(a)
        w.commit_op(a2); w.cut(a2)
        pair = [a, a2]
        for d in pair:   # both upload their seq 2 segment
            run_engine_until(w, d, lambda: any(
                s.dev == "A" and s.end == 2 and s.ops[0] == d.op.get(2)
                for s in w.segs.values()), 20)
        winner, loser = pair[first], pair[1 - first]
        run_engine_until(w, winner, lambda: winner.uploaded_seq == 2, 20)
        run_engine_until(w, loser, lambda: loser.dev != "A", 20)
        end_checks(w, phases=True)
        names = sorted(s.name + str(list(s.ops)) for s in w.segs.values()
                       if s.dev == "A" and s.end == 2)
        out.append({"winner": winner.name, "winner op": winner.applied.get(
                        ("A", 2)), "segments at A/2": names,
                    "B applied (A,2)": b.applied.get(("A", 2)),
                    "violations": sorted(w.violations)})
    return out


def scenario_lost_trigger(variant):
    """A status write refused with head == uploaded_seq while the remote
    lost the device's segments (open question lost-operations-trigger).
    B keeps the full log. Counted: what readers can get before B restarts."""
    w = World({"lost_trigger": variant})
    a = DB("A", "A", False)
    b = DB("B", "B", True)
    w.dbs += [a, b]
    settle(w, 3)
    w.commit_op(b); w.commit_op(b); w.cut(b)
    run_engine_until(w, b, lambda: b.uploaded_seq == 2)
    st, _ = w.status["B"]
    w.status["B"] = (st, w.new_etag())  # e.g. an old copy with head 2
    for n in [n for n in w.segs if n.startswith("B/")]:
        del w.segs[n]
    j0 = joiner(w)
    settle(w, 20)          # no restart
    j1 = joiner(w)
    return {"joiner before": j0.vv.get("B", 0),
            "joiner after B's next status write, no restart":
            j1.vv.get("B", 0), "B new ids": w.newids}


def main():
    print(__doc__.split("\n")[0])
    print(f"budget {BUDGET:.0f} s, CAP={CAP}, BLOCK={BLOCK}, "
          f"MAX_DBS={MAX_DBS}")

    print("\n######## Claim: seqs 41 to 46, six segments, crash after three "
          "(discovery-and-upload.md:83)")
    for k in (0, 3, 6):
        r = scenario_41_46(k)
        print(f"   crash after {k} uploads: {r}")

    print("\n######## Claim: a crash or lost response at any step boundary "
          "of one cut costs only repeated requests (discovery-and-upload."
          "md:83)")
    for r in scenario_crash_points():
        print(f"   boundary {r[0]:2d} {r[1]:9s} writes {r[2]:3d} "
              f"new ids {r[3]} uploaded_seq {r[4]} violations {r[5]}")

    for title, evs in SCENARIOS.items():
        scenario_events(title, evs)

    print("\n######## Marker-missed copies that both upload seq 2 "
          "(discovery-and-upload.md:128, copies-and-device-identity.md:16)")
    for r in scenario_clone_race():
        print(f"   {r}")

    print("\n######## Refused write with head == uploaded_seq and lost "
          "segments (OPEN lost-operations-trigger)")
    for v in ("<=", "<"):
        print(f"   variant {v}: {scenario_lost_trigger(v)}")

    budget = BUDGET - (time.monotonic() - START)
    campaign("Crash-only campaign (commits, cuts, crashes, lost "
             "responses, power loss; no copies, no bucket loss)",
             CRASH_KINDS, {}, budget * 0.2, crash_only=True, seed=7)
    campaign("Full campaign, text as written", FULL_KINDS,
             {"lost_trigger": "<=", "renumber_from": "uploaded_seq"},
             budget * 0.35, seed=11)
    campaign("Full campaign, lost-operations-trigger '<' only", FULL_KINDS,
             {"lost_trigger": "<", "renumber_from": "uploaded_seq"},
             budget * 0.2, seed=11)
    campaign("Full campaign, renumber only above the remote's identical "
             "prefix (not in the spec)", FULL_KINDS,
             {"lost_trigger": "<=", "renumber_from": "confirmed"},
             budget * 0.2, seed=11)
    print(f"\ntotal time {time.monotonic() - START:.1f} s")


if __name__ == "__main__":
    main()
