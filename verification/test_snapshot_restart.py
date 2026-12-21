#!/usr/bin/env python3
"""SQLite restart checks for multi-transaction snapshot loads on full-log DBs.

Uses DDL and row-move SQL from docs/storage-sync-next/local-database.md via
test_history_rows, and WAL restart helpers from test_history_resume. Operation
bytes stand in for checked payloads. Claims are limited to stored operation
bytes, chunk integrity and covered snapshot effects in edge, node and
tombstone. Nothing here decodes CBOR, compares forms, updates HLC, runs step 5
catch-up or models power loss. CANDIDATE marks moving covered deferred rows
into op (open question snapshot-deferred-history).

Run with python3 -B verification/test_snapshot_restart.py.
"""

import contextlib
import pathlib
import sqlite3
import tempfile
import unittest

from test_history_resume import BEGIN, COMMIT, G, R, connect, peek, put, run
from test_history_rows import (
    A, B, C, CAP, MOVE_STEPS, Base, digest, orphans, segment_bytes,
    table_ddl, write,
)

MAT_TABLES = ('edge', 'node', 'tombstone')
LOG_TABLES = ('op', 'op_chunk', 'deferred', 'deferred_chunk')
TABLES = ('meta', 'sync_state', 'version_vector') + LOG_TABLES + MAT_TABLES
MOVE_SQL = tuple(
    s.format(relation='<=').replace(':d', '?').replace(':s', '?')
    for s in MOVE_STEPS
)

N1, N2, L1 = 'Node00000001', 'Node00000002', 'Lbl000000001'
A3_HLC = (21_000, 0)
RETAINED = {
    (B, 1): (segment_bytes(34, CAP + 53), (12_000, 0)),
    (R, 1): (b'op-r1-unannounced', (15_000, 0)),
}
# A:2 is absent from both log tables (real gap). Valid v1 ops A:3..5 carry
# non-NULL clocks, while undecodable C:1 keeps NULL clocks (local-database.md).
DEFERRED = {
    (A, 3): (segment_bytes(31, CAP + 17), 'gap', A3_HLC),
    (A, 4): (segment_bytes(32, CAP + 29), 'gap', (22_000, 0)),
    (A, 5): (segment_bytes(33, CAP + 41), 'gap', (23_000, 0)),
    (C, 1): (b'op-c1-unknown-field', 'unknown kind or key', (None, None)),
}
RET_BYTES = {k: v[0] for k, v in RETAINED.items()}
DEF_BYTES = {k: v[0] for k, v in DEFERRED.items()}

# Plausible admitted snapshots with ordered vectors (A < B < C) and valid NIDs.
# A:1 adds N1, A:2 adds N2, A:3 adds (N1, L1, N2), A:4 removes A:2 and A:3.
# B:1 adds (N1, L1, N1) and kills C:1, whose tombstone is uncovered until S2.
S0 = (((A, 1), (B, 1)), (
    (('tombstone', C, 1, 0), ('node', A, 1, 0, N1)),
    (('edge', B, 1, 0, N1, L1, N1),),
))
S1 = (((A, 3), (B, 1)), (
    (('tombstone', C, 1, 0), ('node', A, 1, 0, N1), ('node', A, 2, 0, N2)),
    (('edge', A, 3, 0, N1, L1, N2), ('edge', B, 1, 0, N1, L1, N1)),
))
S2 = (((A, 4), (B, 1), (C, 1)), (
    (('node', A, 1, 0, N1),),
    (('edge', B, 1, 0, N1, L1, N1),),
))

BY_TAG = 'WHERE device = ? AND seq = ? AND idx = ?'
NOT_DEAD = f'WHERE NOT EXISTS (SELECT 1 FROM tombstone {BY_TAG})'


def row_steps(row):
    kind, d, seq, idx, *rest = row
    if kind == 'tombstone':
        return [
            ('INSERT OR IGNORE INTO tombstone VALUES (?, ?, ?)', d, seq, idx),
            (f'DELETE FROM edge {BY_TAG}', d, seq, idx),
            (f'DELETE FROM node {BY_TAG}', d, seq, idx),
        ]
    cols = ', '.join('?' * (3 + len(rest)))
    sql = f'INSERT OR IGNORE INTO {kind} SELECT {cols} {NOT_DEAD}'
    return [(sql, d, seq, idx, *rest, d, seq, idx)]


def step1_steps():
    """First transaction recording maintenance and source while clearing."""
    return (
        [BEGIN, put('meta', 'maintenance', 'rebuilding'),
         put('sync_state', 'rebuild_source', 'snapshot')]
        + [(f'DELETE FROM {t}',) for t in MAT_TABLES]
        + [('DELETE FROM version_vector',), COMMIT]
    )


def part_steps(rows):
    return [BEGIN] + [s for r in rows for s in row_steps(r)] + [COMMIT]


def finish_steps(snapshot, candidate=False):
    """Last transaction loading final part, vector and covered deferred rows."""
    vector, parts = snapshot
    sqls = MOVE_SQL if candidate else MOVE_SQL[2:]
    body = [s for r in parts[-1] for s in row_steps(r)]
    # CANDIDATE uses plain INSERT so an existing op row fails and rolls back.
    moves = [(s, d, q) for d, q in vector for s in sqls]
    return [BEGIN] + body + moves + [COMMIT]


def split_finish_txs(snapshot, candidate=False):
    """Weak split moving or deleting deferred rows before committing vector."""
    vector, parts = snapshot
    first = MOVE_SQL[:4] if candidate else MOVE_SQL[2:4]
    tx1 = [BEGIN] + [(s, d, q) for d, q in vector for s in first] + [COMMIT]
    tx2 = ([BEGIN] + [s for r in parts[-1] for s in row_steps(r)]
           + [(MOVE_SQL[4], d, q) for d, q in vector] + [COMMIT])
    return tx1, tx2


def full_load(path, snapshot, candidate=False):
    run(path, step1_steps())
    for part in snapshot[1][:-1]:
        run(path, part_steps(part))
    run(path, finish_steps(snapshot, candidate=candidate))


def create_db(path, populated=True):
    """Full-log synced DB joined from S0 with incomplete log lacking A:1."""
    meta = dict(
        graph_id=G, device_id=R, mode='synced', next_seq=2,
        hlc_wall=15_000, hlc_counter=0, maintenance=None, full_log=1,
    )
    with contextlib.closing(connect(path)) as db:
        for name in TABLES:
            db.execute(table_ddl(name))
        db.execute('PRAGMA user_version = 1')
        db.execute('BEGIN IMMEDIATE')
        db.executemany('INSERT INTO meta VALUES (?, ?)', meta.items())
        db.execute("INSERT INTO sync_state VALUES ('uploaded_seq', 0)")
        if populated:
            db.executemany(
                'INSERT INTO version_vector VALUES (?, ?)',
                ((A, 1), (B, 1), (R, 1)),
            )
            db.execute('INSERT INTO node VALUES (?, 1, 0, ?)', (A, N1))
            db.execute(
                'INSERT INTO edge VALUES (?, 1, 0, ?, ?, ?)', (B, N1, L1, N1)
            )
            db.execute('INSERT INTO tombstone VALUES (?, 1, 0)', (C,))
            for (d, seq), (data, (w, c)) in RETAINED.items():
                write(db, 'op', d, seq, data, hlc_wall=w, hlc_counter=c)
            for (d, seq), (data, reason, (w, c)) in DEFERRED.items():
                write(db, 'deferred', d, seq, data, reason=reason,
                      hlc_wall=w, hlc_counter=c)
        db.execute('COMMIT')


def query(path, sql, args=()):
    with contextlib.closing(connect(path)) as db:
        return db.execute(sql, args).fetchall()


def table_state(path, tables=TABLES):
    with contextlib.closing(connect(path)) as db:
        out = {}
        for t in tables:
            cols = '1, 2, 3' if (t in MAT_TABLES or t.endswith('_chunk')) \
                else '1, 2'
            rows = db.execute(f'SELECT * FROM {t} ORDER BY {cols}')
            out[t] = [tuple(map(digest, r)) for r in rows]
        return out


def vv_of(path):
    return query(path, 'SELECT device, seq FROM version_vector ORDER BY 1')


class SnapshotRestartTests(Base):
    def setUp(self):
        tmp = tempfile.TemporaryDirectory()
        self.addCleanup(tmp.cleanup)
        self.root = tmp.name

    def fresh(self, populated=True):
        p = pathlib.Path(tempfile.mkdtemp(dir=self.root)) / 'graph.sqlite3'
        create_db(p, populated=populated)
        return p

    def through_part0(self, snapshot):
        p = self.fresh()
        run(p, step1_steps())
        run(p, part_steps(snapshot[1][0]))
        return p

    def assertAtomicTx(self, path, steps):
        before = table_state(path)
        for stop in range(len(steps)):
            run(path, steps, stop)
            self.assertEqual(table_state(path), before)
        run(path, steps)
        return before, table_state(path)

    def assertNoOrphans(self, path):
        with contextlib.closing(connect(path)) as db:
            self.assertEqual(
                (orphans(db, 'op'), orphans(db, 'deferred')), (0, 0)
            )

    def assertLogs(self, path, moved=(), dropped=()):
        gone = set(moved) | set(dropped)
        want_op = {**RET_BYTES, **{k: DEF_BYTES[k] for k in moved}}
        want_def = {k: v for k, v in DEF_BYTES.items() if k not in gone}
        with contextlib.closing(connect(path)) as db:
            for tbl, want in (('op', want_op), ('deferred', want_def)):
                keys = db.execute(
                    f'SELECT device, seq FROM {tbl} ORDER BY 1, 2'
                ).fetchall()
                self.assertEqual(keys, sorted(want))
                for (d, seq), data in want.items():
                    self.assertStored(db, tbl, d, seq, data)
                self.assertEqual(orphans(db, tbl), 0)
            self.assertTrue(set(want_op).isdisjoint(want_def))

    def clean_materialized(self, snapshot):
        p = self.fresh(populated=False)
        full_load(p, snapshot, candidate=False)
        return table_state(p, MAT_TABLES)

    def test_step1_atomic_and_split_fault(self):
        p = self.fresh()
        before, after = self.assertAtomicTx(p, step1_steps())
        self.assertNotEqual(after, before)
        for t in MAT_TABLES + ('version_vector',):
            self.assertEqual(after[t], [])
        for t in LOG_TABLES:
            self.assertEqual(after[t], before[t])
        self.assertEqual(
            peek(p, 'meta.maintenance', 'sync_state.rebuild_source'),
            ('rebuilding', 'snapshot'),
        )
        self.assertNoOrphans(p)

        # Weak split commits empty vector before recording rebuild_source.
        weak = self.fresh()
        tx1 = step1_steps()
        source = tx1.pop(2)
        self.assertAtomicTx(weak, tx1)
        self.assertEqual(
            peek(weak, 'meta.maintenance', 'sync_state.rebuild_source'),
            ('rebuilding', None),
        )
        self.assertEqual(query(weak, 'SELECT 1 FROM version_vector'), [])
        self.assertNoOrphans(weak)
        self.assertAtomicTx(weak, [BEGIN, source, COMMIT])

    def test_part0_atomic_and_restart_chooses_other_snapshot(self):
        clean_s2 = self.clean_materialized(S2)

        # Middle part commits atomically while vector stays empty.
        mid = self.fresh()
        run(mid, step1_steps())
        before, after = self.assertAtomicTx(mid, part_steps(S1[1][0]))
        self.assertNotEqual(after, before)
        self.assertEqual(after['version_vector'], [])
        self.assertEqual(after['node'], [(A, 1, 0, N1), (A, 2, 0, N2)])
        self.assertEqual(after['tombstone'], [(C, 1, 0)])
        self.assertEqual(after['edge'], [])
        self.assertLogs(mid)

        # Weak restart skips step 1 after S1 part 0 and mixes S1 with S2.
        run(mid, part_steps(S2[1][0]))
        run(mid, finish_steps(S2, candidate=True))
        mixed = table_state(mid, MAT_TABLES)
        self.assertIn((A, 2, 0, N2), mixed['node'])
        self.assertIn((C, 1, 0), mixed['tombstone'])
        self.assertNotEqual(mixed, clean_s2)
        self.assertNoOrphans(mid)

        # Clean restart repeats step 1 after step 1 or after S1 part 0.
        for commit_part0 in (False, True):
            with self.subTest(commit_part0=commit_part0):
                p = self.through_part0(S1) if commit_part0 else self.fresh()
                if not commit_part0:
                    run(p, step1_steps())
                full_load(p, S2, candidate=True)
                self.assertEqual(table_state(p, MAT_TABLES), clean_s2)
                self.assertEqual(vv_of(p), list(S2[0]))
                self.assertLogs(p, moved=((A, 3), (A, 4), (C, 1)))

    def test_step4_atomic_and_split_vector_bytes_fault(self):
        clean_s1 = self.clean_materialized(S1)
        for candidate in (False, True):
            log_kw = {'moved' if candidate else 'dropped': ((A, 3),)}
            with self.subTest(atomic=True, candidate=candidate):
                p = self.through_part0(S1)
                before, after = self.assertAtomicTx(
                    p, finish_steps(S1, candidate)
                )
                self.assertNotEqual(after, before)
                self.assertEqual({t: after[t] for t in MAT_TABLES}, clean_s1)
                self.assertEqual(after['version_vector'], list(S1[0]))
                self.assertLogs(p, **log_kw)

            # Split step 4 changes deferred before committing vector or part 1.
            with self.subTest(split=True, candidate=candidate):
                weak = self.through_part0(S1)
                tx1, tx2 = split_finish_txs(S1, candidate=candidate)
                self.assertAtomicTx(weak, tx1)
                self.assertEqual((vv_of(weak), query(weak, 'SELECT 1 FROM edge')),
                                 ([], []))
                self.assertLogs(weak, **log_kw)
                self.assertAtomicTx(weak, tx2)
                self.assertEqual(table_state(weak, MAT_TABLES), clean_s1)

    def test_restart_after_step4_candidate_move_vs_spec_deletion(self):
        cases = (
            ('S0', S0, ((A, 3),)),
            ('S2', S2, ((A, 3), (A, 4), (C, 1))),
        )
        for label, target, moved in cases:
            clean = self.clean_materialized(target)

            # Current spec deletes covered chunked A:3 in S1 step 4.
            with self.subTest(mode='spec', target=label):
                p = self.fresh()
                full_load(p, S1, candidate=False)
                full_load(p, target, candidate=False)
                self.assertEqual(table_state(p, MAT_TABLES), clean)
                self.assertLogs(p, dropped=moved)

            # CANDIDATE retains bytes in op across S0 fallback and S2.
            # On S0 fallback, A:3 stays in op above version_vector without its
            # deferred row or reason (step 5 retry stays outside scope).
            with self.subTest(mode='candidate', target=label):
                p = self.fresh()
                full_load(p, S1, candidate=True)
                full_load(p, target, candidate=True)
                self.assertEqual(table_state(p, MAT_TABLES), clean)
                self.assertEqual(vv_of(p), list(target[0]))
                self.assertLogs(p, moved=moved)
                clocks = dict(query(
                    p, 'SELECT seq, hlc_wall || "," || hlc_counter FROM op '
                    'WHERE device = ?', (A,),
                ))
                self.assertEqual(clocks[3], f'{A3_HLC[0]},{A3_HLC[1]}')
                if label == 'S0':
                    self.assertEqual(
                        query(p, 'SELECT o.seq FROM op o JOIN version_vector v '
                              'ON o.device = v.device '
                              'WHERE o.device = ? AND o.seq > v.seq', (A,)),
                        [(3,)],
                    )
                else:
                    self.assertEqual(
                        query(p, 'SELECT hlc_wall, hlc_counter FROM op '
                              'WHERE device = ? AND seq = 1', (C,)),
                        [(None, None)],
                    )

    def test_candidate_move_rolls_back_on_existing_chunked_op_row(self):
        p = self.fresh()
        with contextlib.closing(connect(p)) as db:
            db.execute('BEGIN IMMEDIATE')
            write(db, 'op', A, 3, segment_bytes(99, CAP + 19),
                  hlc_wall=A3_HLC[0], hlc_counter=A3_HLC[1])
            db.execute('COMMIT')
        run(p, step1_steps())
        run(p, part_steps(S1[1][0]))
        before = table_state(p)
        with self.assertRaises(sqlite3.IntegrityError):
            run(p, finish_steps(S1, candidate=True))
        self.assertEqual(table_state(p), before)
        self.assertNoOrphans(p)


if __name__ == '__main__':
    unittest.main()
