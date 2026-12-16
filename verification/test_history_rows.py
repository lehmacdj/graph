#!/usr/bin/env python3
"""Storage-boundary checks for op, deferred and their chunk tables.

Runs the DDL of docs/storage-sync-next/local-database.md in in-memory
SQLite. Operation bytes are opaque stand-ins for bytes that an already
checked segment supplied: nothing here decodes CBOR, decides whether an
operation applies, or chooses between forms of one (device, seq) held in
both op and deferred.

Run: python3 -B verification/test_history_rows.py
"""

import contextlib
import hashlib
import pathlib
import random
import sqlite3
import unittest

DOCS = pathlib.Path(__file__).resolve().parent.parent / 'docs/storage-sync-next'
TABLES = ('op', 'op_chunk', 'deferred', 'deferred_chunk', 'version_vector')
CAP = 4 * 1024 * 1024 - 64 * 1024  # the item cap of Operations: Limits
A, B, C = (bytes([i]) * 16 for i in (1, 2, 3))


def table_ddl(name):
    """The one CREATE TABLE statement for name in the schema chapter."""
    lines = (DOCS / 'local-database.md').read_text().splitlines()
    starts = [i for i, line in enumerate(lines)
              if line.startswith(f'CREATE TABLE {name} (')]
    if len(starts) != 1:
        raise LookupError(f'{len(starts)} CREATE TABLE {name} in the doc')
    statement = ''
    for line in lines[starts[0]:]:
        statement += line + '\n'
        if sqlite3.complete_statement(statement):
            return statement
    raise LookupError(f'CREATE TABLE {name} has no end')


def open_db():
    db = sqlite3.connect(':memory:', isolation_level=None)
    for name in TABLES:
        db.execute(table_ddl(name))
    return db


@contextlib.contextmanager
def transaction(db):
    db.execute('BEGIN IMMEDIATE')
    try:
        yield
    except BaseException:
        db.execute('ROLLBACK')
        raise
    db.execute('COMMIT')


def segment_bytes(seed, length):
    """Deterministic, nonuniform bytes, so that reordered chunks differ."""
    return random.Random(seed).randbytes(length)


def split(data):
    """Chunk rows of at most the cap, numbered from 0, as views (no copies)."""
    view = memoryview(data)
    return [(n, view[i:i + CAP])
            for n, i in enumerate(range(0, len(data), CAP))]


def write(db, table, device, seq, data, **columns):
    """Writes or replaces one stored operation and its chunk rows."""
    db.execute(f'DELETE FROM {table}_chunk WHERE device = ? AND seq = ?',
               (device, seq))
    columns.update(device=device, seq=seq, length=len(data),
                   bytes=data if len(data) <= CAP else None)
    values = ', '.join('?' for _ in columns)
    db.execute(f'INSERT OR REPLACE INTO {table} ({", ".join(columns)}) '
               f'VALUES ({values})',
               tuple(columns.values()))
    if len(data) > CAP:
        db.executemany(f'INSERT INTO {table}_chunk VALUES (?, ?, ?, ?)',
                       [(device, seq, n, c) for n, c in split(data)])


# Plain INSERT deliberately fails on an existing op row. Choosing
# between forms requires a comparison outside this storage check.
MOVE_STEPS = (
    'INSERT INTO op (device, seq, hlc_wall, hlc_counter, length, bytes) '
    'SELECT device, seq, hlc_wall, hlc_counter, length, bytes FROM deferred '
    'WHERE device = :d AND seq {relation} :s',
    'INSERT INTO op_chunk (device, seq, n, bytes) SELECT device, seq, n, '
    'bytes FROM deferred_chunk WHERE device = :d AND seq {relation} :s',
    'DELETE FROM deferred_chunk WHERE device = :d AND seq {relation} :s',
    'DELETE FROM deferred WHERE device = :d AND seq {relation} :s',
    'INSERT OR REPLACE INTO version_vector VALUES (:d, :s)',
)


class Interrupted(Exception):
    pass


def move_rows(db, positions, relation, fail_after):
    step = 0
    for device, seq in positions:
        for sql in MOVE_STEPS:
            db.execute(sql.format(relation=relation), {'d': device, 's': seq})
            if step == fail_after:
                raise Interrupted(step)
            step += 1


def move_to_op(db, device, seq, fail_after=None):
    """Storage part of a retry after admission. Assumes no orphan chunks."""
    with transaction(db):
        if not db.execute('SELECT 1 FROM deferred WHERE device = ? AND '
                          'seq = ?', (device, seq)).fetchone():
            return False
        (v,) = db.execute('SELECT coalesce(max(seq), 0) FROM version_vector '
                          'WHERE device = ?', (device,)).fetchone()
        if v != seq - 1:
            raise ValueError(f'vector entry {v}: seq {seq} is not next')
        move_rows(db, [(device, seq)], '=', fail_after)
    return True


def finish_snapshot(db, vector, fail_after=None):
    """Candidate for a full log. The load has already cleared the vector."""
    with transaction(db):
        move_rows(db, vector.items(), '<=', fail_after)

def digest(value):
    """Long blobs as length and hash, so failures print short messages."""
    if isinstance(value, (bytes, memoryview)) and len(value) > 32:
        return len(value), hashlib.sha256(value).hexdigest()
    return value


def state(db):
    """Every row of every table, in key order."""
    result = {}
    for t in TABLES:
        order = 'device, seq, n' if t.endswith('_chunk') else 'device, seq'
        rows = db.execute(f'SELECT * FROM {t} ORDER BY {order}')
        result[t] = [tuple(map(digest, r)) for r in rows]
    return result


def without(snapshot, key):
    """A state() snapshot with key's operation rows and the vector left out."""
    return {t: [r for r in rows if r[:2] != key]
            for t, rows in snapshot.items() if t != 'version_vector'}


def orphans(db, table):
    """Chunk rows whose parent is missing or holds its bytes itself."""
    return db.execute(
        f'SELECT count(*) FROM {table}_chunk c WHERE NOT EXISTS (SELECT 1 '
        f'FROM {table} p WHERE p.device = c.device AND p.seq = c.seq '
        f'AND p.bytes IS NULL)').fetchone()[0]


class Base(unittest.TestCase):
    def new_db(self):
        db = open_db()
        self.addCleanup(db.close)
        return db

    def assertStored(self, db, table, device, seq, data):
        length, inline = db.execute(
            f'SELECT length, bytes FROM {table} WHERE device = ? AND seq = ?',
            (device, seq)).fetchone()
        rows = db.execute(
            f'SELECT n, bytes FROM {table}_chunk WHERE device = ? AND seq = ? '
            f'ORDER BY n', (device, seq))
        self.assertEqual(length, len(data))
        if len(data) <= CAP:
            self.assertEqual(digest(inline), digest(data))
            self.assertIsNone(rows.fetchone())
        else:
            self.assertIsNone(inline)
            # Check the stream independently of split(). Short intermediate
            # chunks are allowed, as long as all bytes arrive in order.
            offset = 0
            for index, (n, chunk) in enumerate(rows):
                self.assertEqual(index, n)
                self.assertTrue(0 < len(chunk) <= CAP)
                end = offset + len(chunk)
                self.assertEqual(digest(chunk),
                                 digest(memoryview(data)[offset:end]))
                offset = end
            self.assertEqual(offset, length)
        self.assertEqual(orphans(db, table), 0)


class StoredRows(Base):
    def test_schema_and_cap_come_from_the_docs(self):
        self.assertIn(f'({CAP:,} bytes)', (DOCS / 'operations.md').read_text())
        self.assertRaises(LookupError, table_ddl, 'no_such_table')
        names = self.new_db().execute('SELECT name FROM sqlite_master')
        self.assertEqual(sorted(r[0] for r in names), sorted(TABLES))

    def test_lengths_around_the_cap(self):
        db = self.new_db()
        for table, extra in (('op', {}), ('deferred', {'reason': 'gap'})):
            for seq, length in enumerate((CAP - 1, CAP, CAP + 1), start=1):
                with self.subTest(table=table, length=length):
                    data = segment_bytes(length, length)
                    with transaction(db):
                        write(db, table, A, seq, data, **extra)
                    self.assertStored(db, table, A, seq, data)

    def test_replacing_keeps_neighbours_and_leaves_no_orphans(self):
        db = self.new_db()
        with transaction(db):
            write(db, 'op', A, 1, segment_bytes(1, 2 * CAP + 5))
            write(db, 'op', B, 2, segment_bytes(2, CAP + 3))
        neighbours = state(db)
        for seed, length in ((3, 3 * CAP - 1), (4, CAP + 7), (5, 100)):
            data = segment_bytes(seed, length)
            with transaction(db):
                write(db, 'op', A, 2, data)
            self.assertStored(db, 'op', A, 2, data)
            self.assertEqual(without(state(db), (A, 2)),
                             without(neighbours, (A, 2)))

    def test_control_parent_alone_leaves_stale_chunks(self):
        db = self.new_db()
        with transaction(db):
            write(db, 'op', A, 1, segment_bytes(6, 2 * CAP + 1))
            write(db, 'deferred', A, 1, segment_bytes(7, CAP + 1), reason='gap')
        with transaction(db):
            db.execute('INSERT OR REPLACE INTO op (device, seq, length, bytes) '
                       "VALUES (?, 1, 3, x'010203')", (A,))
            db.execute('DELETE FROM deferred WHERE device = ?', (A,))
        self.assertEqual((orphans(db, 'op'), orphans(db, 'deferred')), (3, 2))


class MoveFromDeferred(Base):
    def test_move_rolls_back_retries_and_repeats(self):
        cases = ((2 * CAP + 11, None, None), (CAP, 1765843200000, 7))
        for length, wall, counter in cases:
            with self.subTest(length=length, wall=wall), \
                    contextlib.closing(open_db()) as db:
                data = segment_bytes(length, length)
                with transaction(db):
                    db.execute('INSERT INTO version_vector VALUES (?, 2), '
                               '(?, 1)', (A, B))
                    write(db, 'op', A, 2, segment_bytes(8, CAP + 2))
                    write(db, 'deferred', A, 3, data, reason='gap',
                          hlc_wall=wall, hlc_counter=counter)
                    for device, seq in ((A, 4), (B, 3)):
                        write(db, 'deferred', device, seq,
                              segment_bytes(seq, CAP + 2), reason='gap')
                before = state(db)
                self.assertRaises(ValueError, move_to_op, db, A, 4)
                self.assertEqual(state(db), before)
                for step in range(len(MOVE_STEPS)):
                    with self.assertRaises(Interrupted):
                        move_to_op(db, A, 3, fail_after=step)
                    self.assertFalse(db.in_transaction)
                    self.assertEqual(state(db), before)

                self.assertTrue(move_to_op(db, A, 3))
                self.assertStored(db, 'op', A, 3, data)
                self.assertEqual(db.execute(
                    'SELECT hlc_wall, hlc_counter FROM op WHERE device = ? '
                    'AND seq = 3', (A,)).fetchone(), (wall, counter))
                after = state(db)
                self.assertEqual(without(after, (A, 3)),
                                 without(before, (A, 3)))
                for t in ('deferred', 'deferred_chunk'):
                    self.assertNotIn((A, 3), [r[:2] for r in after[t]])
                self.assertEqual(after['version_vector'], [(A, 3), (B, 1)])
                self.assertEqual(orphans(db, 'deferred'), 0)
                self.assertFalse(move_to_op(db, A, 3))
                self.assertEqual(state(db), after)

    def test_snapshot_through_a_gap_is_atomic_across_writers(self):
        db = self.new_db()
        vector = {A: 3, B: 1}
        data = segment_bytes(11, CAP + 1)
        # 1 from A is missing. 4 from A and all of C remain uncovered.
        with transaction(db):
            for device, seq in ((A, 2), (A, 4), (C, 1)):
                write(db, 'deferred', device, seq, data, reason='gap')
            write(db, 'deferred', A, 3, b'unknown', reason='unknown kind or key')
            write(db, 'deferred', B, 1, b'waiting', reason='clock drift',
                  hlc_wall=1765843200000, hlc_counter=7)
        before = state(db)
        for i in range(len(vector) * len(MOVE_STEPS)):
            self.assertRaises(Interrupted, finish_snapshot, db, vector, i)
            self.assertEqual(state(db), before)

        finish_snapshot(db, vector)
        self.assertStored(db, 'op', A, 2, data)
        self.assertStored(db, 'op', A, 3, b'unknown')
        self.assertStored(db, 'op', B, 1, b'waiting')
        self.assertStored(db, 'deferred', A, 4, data)
        self.assertStored(db, 'deferred', C, 1, data)
        after = state(db)
        self.assertEqual(after['version_vector'], list(vector.items()))
        self.assertEqual([r[:2] for r in after['op']], [(A, 2), (A, 3), (B, 1)])
        self.assertEqual([r[:2] for r in after['deferred']], [(A, 4), (C, 1)])
        finish_snapshot(db, vector)
        self.assertEqual(state(db), after)

    def test_two_copies_require_reconciliation(self):
        db = self.new_db()
        with transaction(db):
            write(db, 'op', B, 1, b'stored')
            write(db, 'deferred', B, 1, b'other', reason='gap')
            write(db, 'deferred', A, 2, b'earlier', reason='gap')
        before = state(db)
        with self.assertRaises(sqlite3.IntegrityError):
            finish_snapshot(db, {A: 2, B: 1})
        self.assertEqual(state(db), before)


if __name__ == '__main__':
    unittest.main()
