"""Reads a SQLite graph (its tables, log and blobs), checks that they agree,
and compares it with what the rules say."""
import collections
import hashlib
import os
import sqlite3
import sys

import rules

sys.path.insert(0, str(rules.ROOT_DIR / "formalization"))
import graph_log  # noqa: E402

INLINE = 1024
EMPTY = ("tombstone", "segment", "segment_change", "device", "blob_want",
         "sync_state")


class Result:
    def __init__(self, path, known):
        """known: the nodes that go by their ids"""
        self.problems = []
        db = sqlite3.connect(
            "file:%s/graph.sqlite3?mode=ro" % path, uri=True)
        try:
            self.read(db, path, known)
        finally:
            db.close()

    def check(self, ok, what):
        if not ok:
            self.problems.append(what)

    def read(self, db, path, known):
        def rows(query):
            return db.execute(query).fetchall()
        self.check(rows("PRAGMA user_version") == [(4,)], "user_version")
        self.check(rows("PRAGMA integrity_check") == [("ok",)], "integrity")
        for table in EMPTY:
            self.check(not rows("SELECT * FROM " + table), table)
        meta = dict(rows("SELECT key, value FROM meta"))
        changes = rows("SELECT n, state, not_sent, previous, device, "
                       "hlc_wall, hlc_counter, id FROM change")
        self.check(len(changes) == 1, "%d changes" % len(changes))
        n, *state, device, wall, counter, name = changes[0]
        self.stamp = wall, counter
        self.check(state == [3, 1, None], "the row of the change")
        self.check(
            [meta.get(k) for k in ("mode", "maintenance", "previous",
                                   "device_id", "hlc_wall", "hlc_counter")]
            == ["local", None, n, device, wall, counter], "meta")
        self.problems += ["log and tables: " + d
                          for d in graph_log.check_database(db)]
        data = graph_log.stored(db)[name].data
        verdict, own, change = graph_log.classify(data)
        self.check((verdict, own) == ("valid", name), "the change")
        self.check(change.imported, "no import flag")
        self.check({a[0] for a in change.actions} <= {1, 3, 5}, "actions")

        edges = sorted(rows("SELECT s, l, o FROM edge"))
        self.check(len(edges) == len(set(edges)), "an edge twice")
        blobs = self.blobs(path)
        content = {}
        for x, digest, size, inline in rows(
                "SELECT n, hash, size, inline FROM data"):
            self.check(x not in content and digest, "versions of " + x)
            self.check((inline is not None) == (size <= INLINE),
                       "inline or blob: " + x)
            content[x] = blobs.get(digest) if inline is None else inline
            self.check(content[x] is not None and len(content[x]) == size,
                       "the content of " + x)
        self.check(set(blobs) == {r[0] for r in rows(
            "SELECT hash FROM data WHERE inline IS NULL")}, "unused blobs")
        self.name(edges, content, known)
        c = self.called
        self.edges = {(c(s), c(l), c(o)) for s, l, o in edges}
        self.data = {c(x): v for x, v in content.items()}
        self.nodes = {c(x) for x, in rows("SELECT n FROM node")}
        self.times = {c(r[0]): r[1:] for r in rows("SELECT * FROM node_time")}
        self.adds = {}
        for a in change.actions:
            if a[0] == 3:
                self.adds.setdefault(c(a[1]), collections.Counter())[a[2]] += 1

    def blobs(self, path):
        found = {}
        for root, _, names in os.walk(os.path.join(path, "blobs")):
            for name in names:
                with open(os.path.join(root, name), "rb") as f:
                    content = f.read()
                digest = hashlib.sha256(content)
                self.check(digest.hexdigest() == name and
                           os.path.basename(root) == name[:2], "blob " + name)
                found[digest.digest()] = content
        beside = {n for n in os.listdir(path)} - {
            "graph.sqlite3", "graph.sqlite3-wal", "graph.sqlite3-shm",
            "blobs", "sync.lock", "long-write.lock", "waiting-edit.lock"}
        self.check(not beside, "other files: %s" % beside)
        return found

    def name(self, edges, content, known):
        """Names the nodes that the import made by what they are"""
        self.id_of, names = {}, {}
        self.called = lambda x: names.get(x, x)

        def call(x, name):
            if x not in known and x not in names:
                self.check(name not in self.id_of, "twins of %r" % (name,))
                while name in self.id_of:
                    name += (x,)
                names[x], self.id_of[name] = name, x

        def text(x):
            return (content.get(x) or b"?").decode("utf-8", "replace") \
                if content.get(x) != b"" else ""
        kinds = {}
        for s, l, o in edges:
            if s == rules.PLAIN and l == o:
                call(o, ("label", text(o)))
        for s, l, o in edges:
            if s == rules.HTTPS:
                call(o, ("domain", text(l)))
            if s == rules.MIME and l != rules.MEMBER:
                call(o, ("kind", text(l)))
                kinds.setdefault(o, text(l))
        for s, l, o in edges:
            if s in kinds:
                call(o, ("type", kinds[s], text(l)))


def compare(expected, result):
    """What differs, each as a line"""
    found = list(result.problems)
    for name in "nodes", "edges":
        a, b = getattr(expected, name), getattr(result, name)
        found += ["%s missing: %r" % (name, x) for x in a - b]
        found += ["%s extra: %r" % (name, x) for x in b - a]
    for x in set(expected.data) | set(result.data):
        a, b = expected.data.get(x), result.data.get(x)
        if a != b:
            found.append("data of %r: %r, found %r" % (
                x, a and a[:60], b and b[:60]))
    for x, times in expected.adds.items():
        known = [(t, 0) for t in times if t is not None]
        want = collections.Counter(known or [None])
        got = result.adds.get(x, collections.Counter())
        # A system node also has the add-node of the hierarchy
        if got != want and not (x in rules.FIXED and got == want +
                                collections.Counter([None])):
            found.append("add-nodes of %r: %r, found %r" % (x, want, got))
        times = [min(t, result.stamp) for t in known]
        row = (*min(times), *max(times)) if times else (None,) * 4
        if result.times.get(x) != row:
            found.append("times of %r: %r, found %r" % (
                x, row, result.times.get(x)))
    return found + ["times extra: %r" % (x,)
                    for x in set(result.times) - set(expected.adds)]
