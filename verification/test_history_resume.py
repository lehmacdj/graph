#!/usr/bin/env python3
"""Restart checks for resuming uploads of history (resuming-history-upload).

Local state only: a SQLite file in a temporary directory with the DDL of
docs/storage-sync-next/local-database.md (via test_history_rows), and
operations as opaque bytes. A restart closes the connection, which rolls
back an open transaction, and reopens the file. Nothing here models power
loss, CBOR, the engine, the remote or a settled rule. CANDIDATE marks a
proposal under test.

Run: python3 -B verification/test_history_resume.py
"""

import contextlib
import pathlib
import sqlite3
import tempfile
import unittest

from test_history_rows import table_ddl

TABLES = ('meta', 'op', 'op_chunk', 'version_vector', 'deferred',
          'deferred_chunk', 'sync_state')
S, G = b'\x07' * 16, b'\x08' * 16  # the source's and the target's graph id
R, A = b'\x09' * 16, b'\x01' * 16  # own device, inherited device
KEY_ID = '0f' * 16
BOUND = 'history_own_seq'  # CANDIDATE: last own seq at the local step
JOB = 'history_upload'  # with the CANDIDATE value 'switch'
BEGIN, COMMIT = ('BEGIN IMMEDIATE',), ('COMMIT',)


def connect(path):
    db = sqlite3.connect(str(path), isolation_level=None)
    for pragma in ('journal_mode = WAL', 'foreign_keys = OFF',
                   'synchronous = NORMAL', 'checkpoint_fullfsync = 1',
                   'busy_timeout = 5000', 'journal_size_limit = 67108864'):
        db.execute('PRAGMA ' + pragma)
    return db


def put(table, key, value):
    return f'INSERT OR REPLACE INTO {table} VALUES (?, ?)', key, value


def drop(table, key):
    return f'DELETE FROM {table} WHERE key = ?', key


def execute(db, steps):
    for sql, *args in steps:
        db.execute(sql, args)


def run(path, steps, stop=None):
    """Runs steps, or only the first stop of them, then restarts."""
    with contextlib.closing(connect(path)) as db:
        execute(db, steps[:stop])


def get(db, table, key):
    row = db.execute(f'SELECT value FROM {table} WHERE key = ?',
                     (key,)).fetchone()
    return row[0] if row else None


def peek(path, *names):
    """Values of 'table.key' names; 'op.A' counts A's op rows."""
    count = 'SELECT count(*) FROM op WHERE device = ?'
    with contextlib.closing(connect(path)) as db:
        return tuple(db.execute(count, (A,)).fetchone()[0] if n == 'op.A'
                     else get(db, *n.split('.')) for n in names)


def projection(path):
    """user_version and every row of every table in TABLES."""
    with contextlib.closing(connect(path)) as db:
        rows = {t: db.execute(f'SELECT * FROM {t} ORDER BY 1, 2').fetchall()
                for t in TABLES}
        rows['user_version'] = db.execute('PRAGMA user_version').fetchone()
    return rows


def record(device, seq):
    """An opaque operation, covered by the vector, with its clock."""
    return [('INSERT INTO op VALUES (?, ?, ?, 0, 2, ?)', device, seq,
             1000 + seq, device[:1] + bytes([seq])),
            ('INSERT OR REPLACE INTO version_vector VALUES (?, ?)', device,
             seq), put('meta', 'hlc_wall', 1000 + seq)]


def create(path, graph, foreign=(), full_log=1):
    """A local graph of device R whose log holds foreign operations."""
    meta = dict(graph_id=graph, device_id=R, mode='local', next_seq=1,
                hlc_wall=0, hlc_counter=0, maintenance=None, full_log=full_log)
    run(path, [(table_ddl(t),) for t in TABLES]
        + [('PRAGMA user_version = 1',)]
        + [put('meta', k, v) for k, v in meta.items()]
        + [BEGIN] + [s for d, q in foreign for s in record(d, q)] + [COMMIT])


def client_edit(path):
    """A client write under the fixed id R.

    Checks the version and maintenance, then takes next_seq inside.
    """
    with contextlib.closing(connect(path)) as db:
        db.execute('BEGIN IMMEDIATE')
        (version,) = db.execute('PRAGMA user_version').fetchone()
        if version != 1 or get(db, 'meta', 'maintenance') is not None:
            raise AssertionError('client cannot edit this database')
        seq = get(db, 'meta', 'next_seq')
        execute(db, record(R, seq) + [put('meta', 'next_seq', seq + 1), COMMIT])


# Merging graphs, step 2; the configuration entry changes before CONFIGURED.
UNION_STEP = [
    BEGIN, put('meta', 'maintenance', 'new-identity'),
    put('meta', 'graph_id', G), put('sync_state', 'key_id', KEY_ID),
    put('meta', 'mode', 'synced'),
    put('sync_state', 'history_upload', 'union'),
    put('sync_state', 'uploaded_seq', 0), drop('sync_state', 'uploaded_key'),
    drop('sync_state', 'uploaded_etag'), ('DELETE FROM deferred_chunk',),
    ('DELETE FROM deferred',),
    put('sync_state', 'merge_remote', '{}'), put('meta', 'maintenance', None),
    COMMIT]
LAST = "INSERT OR REPLACE INTO sync_state SELECT ?, value - 1 FROM meta " \
    "WHERE key = 'next_seq'"
BOUND_STEP = UNION_STEP[:-1] + [(LAST, BOUND), COMMIT]
CONFIGURED = [BEGIN, drop('sync_state', 'merge_remote'), COMMIT]
CUT = [('PRAGMA synchronous = FULL',), ('PRAGMA fullfsync = 1',), BEGIN,
       (LAST, 'cut_seq'), COMMIT]
# Switching to synced, then the step after the directory create succeeded.
SWITCH_STEP = [BEGIN, put('meta', 'mode', 'synced'),
               put('sync_state', 'key_id', KEY_ID),
               put('sync_state', 'first_sync_pending', 1), COMMIT]
ARMED_SWITCH = SWITCH_STEP[:-1] + [put('sync_state', JOB, 'switch'), COMMIT]
CLEAR_GATE = [BEGIN, drop('sync_state', 'first_sync_pending'), COMMIT]
GATE_TO_JOB = [BEGIN, drop('sync_state', 'first_sync_pending'),
               put('sync_state', JOB, 'switch'), COMMIT]
SPLIT_GATE = GATE_TO_JOB[:2] + [COMMIT, BEGIN] + GATE_TO_JOB[2:]
# After the final status is confirmed; a full log keeps A's operation.
UNLESS_FULL = " = ? AND (SELECT value FROM meta WHERE key = 'full_log') = 0"
RELEASE = [BEGIN, ('DELETE FROM op_chunk WHERE device' + UNLESS_FULL, A),
           ('DELETE FROM op WHERE device' + UNLESS_FULL, A),
           drop('sync_state', JOB), COMMIT]
SPLIT_RELEASE = [BEGIN, RELEASE[3], COMMIT, BEGIN] + RELEASE[1:3] + [COMMIT]


def union(path, own_before, step=UNION_STEP):
    """Always finish with two edits and a cut through 2."""
    create(path, S)
    for _ in range(own_before):
        client_edit(path)
    run(path, step + CONFIGURED)
    for _ in range(own_before, 2):
        client_edit(path)
    run(path, CUT)


def switched(path, full_log=1, steps=SWITCH_STEP):
    create(path, G, [(A, 1)], full_log)
    run(path, steps)


class Restarts(unittest.TestCase):
    def setUp(self):
        tmp = tempfile.TemporaryDirectory()
        self.addCleanup(tmp.cleanup)
        self.root = tmp.name

    def fresh(self):
        """A path for graph.sqlite3 in a new graph directory."""
        return pathlib.Path(tempfile.mkdtemp(dir=self.root)) / 'graph.sqlite3'

    def restarts(self, prepare, steps, *names):
        """What a restart sees after each prefix of steps, on a new fixture."""
        seen = []
        for stop in range(len(steps) + 1):
            path = self.fresh()
            prepare(path)
            run(path, steps, stop)
            seen.append(peek(path, *names))
        return seen

    def union_state(self, own_before, step):
        path = self.fresh()
        union(path, own_before, step)
        return projection(path)

    def test_current_fields_do_not_identify_the_union_end(self):
        p = self.union_state(0, UNION_STEP)
        for end in (1, 2):
            self.assertEqual(p, self.union_state(end, UNION_STEP))
        self.assertEqual(set(p['sync_state']), {
            ('cut_seq', 2), ('history_upload', 'union'), ('uploaded_seq', 0),
            ('key_id', KEY_ID)})
        self.assertLessEqual({('graph_id', G), ('device_id', R),
                              ('mode', 'synced'), ('next_seq', 3),
                              ('full_log', 1), ('maintenance', None)},
                             set(p['meta']))
        self.assertEqual(p['version_vector'], [(R, 2)])
        self.assertEqual([r[:2] for r in p['op']], [(R, 1), (R, 2)])

    def test_candidate_bound_tells_them_apart_and_commits_atomically(self):
        baseline = self.union_state(0, UNION_STEP)
        for end in (0, 1, 2):
            saved = self.union_state(end, BOUND_STEP)
            saved['sync_state'].remove((BOUND, end))
            self.assertEqual(saved, baseline)  # only the saved end differs

        def prepare(path):
            create(path, S)
            client_edit(path)
        seen = self.restarts(prepare, BOUND_STEP, 'meta.graph_id',
                             'sync_state.history_upload', 'sync_state.' + BOUND)
        self.assertEqual(set(seen), {(S, None, None), (G, 'union', 1)})

    def test_intent_protects_switch_from_start(self):
        names = ('meta.mode', 'sync_state.first_sync_pending',
                 'sync_state.' + JOB, 'op.A')
        for full_log in (0, 1):
            with self.subTest(full_log=full_log):
                def prepare(path):
                    create(path, G, [(A, 1)], full_log)

                before = ('local', None, None, 1)
                gated = ('synced', 1, 'switch', 1)
                ready = ('synced', None, 'switch', 1)
                steps = ARMED_SWITCH + CLEAR_GATE
                seen = self.restarts(prepare, steps, *names)
                self.assertEqual(seen[:len(ARMED_SWITCH)],
                                 [before] * len(ARMED_SWITCH))
                self.assertEqual(seen[len(ARMED_SWITCH):-1],
                                 [gated] * len(CLEAR_GATE))
                self.assertEqual(seen[-1], ready)

    def test_restart_finds_the_gate_or_the_job(self):
        names = ('sync_state.first_sync_pending', 'sync_state.' + JOB, 'op.A')
        seen = self.restarts(switched, GATE_TO_JOB, *names)
        ends = (1, None, 1), (None, 'switch', 1)
        self.assertEqual((seen[0], seen[-1]), ends)
        self.assertEqual(set(seen), set(ends))
        control = self.restarts(switched, SPLIT_GATE, *names)
        self.assertIn((None, None, 1), control)  # neither gate nor job

    def test_release_drops_job_and_in_transit_op_together(self):
        names = ('sync_state.' + JOB, 'op.A')
        for full_log, end in ((0, (None, 0)), (1, (None, 1))):
            def prepare(path):
                switched(path, full_log, SWITCH_STEP + GATE_TO_JOB)
            with self.subTest(full_log=full_log):
                seen = self.restarts(prepare, RELEASE, *names)
                self.assertEqual((seen[0], seen[-1]), (('switch', 1), end))
                self.assertEqual(set(seen), {('switch', 1), end})
        control = self.restarts(
            lambda path: switched(path, 0, SWITCH_STEP + GATE_TO_JOB),
            SPLIT_RELEASE, *names)
        self.assertIn((None, 1), control)  # an in-transit row with no job


if __name__ == '__main__':
    unittest.main()
