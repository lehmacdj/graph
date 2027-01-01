#!/usr/bin/env python3
"""Whether a new graph is on stable storage before it gets its name.

A join makes the graph in its place, and then flushes the names that lead to it
(local-database.md, Durability).
An import of node files, a backup and a rebuild into a new directory build the
graph in a hidden directory and then rename it (docs/storage-sync/blobs.md,
The local store). This runs them with a library that writes down each write, flush and rename
(trace.c). At the rename, each file and directory of the graph must have been
flushed since it was last changed. Afterwards, the directory above it must be.

"hand" is fsync, which on Apple platforms only gives the data to the drive.
"full" is F_FULLFSYNC, after which the drive has stored all that it was given.

    GE=/path/to/ge GRAPH_SYNCD_FOR_TESTS=/path/to/graph-syncd-for-tests \
      ./check.py

It needs macOS and cc. Run it outside a sandbox, since ge opens node files
through macOS's file coordination. A program that is signed with the hardened
runtime doesn't load the library, and the check then fails.
"""
import os
import pathlib
import subprocess
import sys
import tempfile
import time
import unittest

HERE = pathlib.Path(__file__).resolve().parent
sys.path.insert(0, str(HERE.parent / "import"))
import generate  # noqa: E402


def below(path, directory):
    return path == directory or path.startswith(directory + "/")


class Disk:
    """What isn't stored yet"""
    def __init__(self):
        self.changed, self.given = set(), set()

    def missing(self, directory):
        return sorted(p for p in self.changed | self.given
                      if below(p, directory))

    def change(self, *paths):
        self.changed.update(paths)
        self.given.difference_update(paths)

    def take(self, kind, path, new):
        above = os.path.dirname(path)
        if kind == "write":
            self.change(path)
        elif kind == "new":
            self.change(path, above)
        elif kind == "gone":
            self.changed.discard(path)
            self.given.discard(path)
        elif kind in ("hand", "full"):
            if path in self.changed:
                self.changed.remove(path)
                self.given.add(path)
            if kind == "full":
                self.given.clear()
        elif kind == "rename":
            self.changed, self.given = (
                {new + p[len(path):] if below(p, path) else p for p in paths}
                for paths in (self.changed, self.given))
            self.change(above, os.path.dirname(new))


def faults(events, target):
    """What wasn't stored when the target got its name, and afterwards"""
    disk, found, renames = Disk(), [], 0
    for kind, path, new in events:
        if kind == "rename" and new == target:
            renames += 1
            found += ["before its name: " + p[len(path):]
                      for p in disk.missing(path)]
        disk.take(kind, path, new)
    if renames != 1:
        found.append("%d renames to the target" % renames)
    # The program may go on and open the graph
    if os.path.dirname(target) in disk.changed | disk.given:
        found.append("at the end: the directory above")
    return found


def faults_in_place(events, top):
    """What wasn't stored when the last name was that a new graph needs, the
    one in the directory that was there"""
    disk, found = Disk(), ["never: " + top]
    for event in events:
        was_missing = top in disk.changed | disk.given
        disk.take(*event)
        if was_missing and top not in disk.changed | disk.given:
            # SQLite makes the file of the shared memory anew after a restart.
            # blobs/ is empty, and whoever makes something in it flushes it.
            found = [p[len(top):] for p in disk.missing(top)
                     if not p.endswith(("-shm", "/blobs"))]
    return found


def faults_of_edit(events, graph):
    """What wasn't stored when a file of data got its name, when the change
    that refers to it was written, and when the program ended"""
    disk, found, names = Disk(), [], 0
    for kind, path, new in events:
        if kind == "rename" and below(new, graph + "/blobs"):
            names += 1
            found += ["before its name: " + p for p in disk.missing(path)]
        if kind == "write" and path.endswith("-wal") and names:
            found += ["before the change: " + p
                      for p in disk.missing(graph + "/blobs")]
        disk.take(kind, path, new)
    if not names:
        found.append("no file")
    return found + ["at the end: " + p for p in disk.missing(graph)
                    if not p.endswith("-shm")]


class Flushes(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        cls.folder = tempfile.TemporaryDirectory()
        cls.root = os.path.realpath(cls.folder.name)
        cls.library = cls.root + "/trace.dylib"
        os.mkdir(cls.root + "/history")
        subprocess.run(["cc", "-dynamiclib", "-O1", "-Wall", "-Werror", "-o",
                        cls.library, HERE / "trace.c"], check=True)

    @classmethod
    def tearDownClass(cls):
        cls.folder.cleanup()

    def events(self, *arguments, program="GE"):
        log = self.root + "/log"
        if os.path.exists(log):
            os.remove(log)
        run = subprocess.run(
            [os.environ[program], *arguments], capture_output=True, text=True,
            stdin=subprocess.DEVNULL, env={
                **os.environ, "DYLD_INSERT_LIBRARIES": self.library,
                "FLUSH_TRACE": log, "XDG_DATA_HOME": self.root + "/history"})
        if run.returncode and "--import-node-files" in arguments:
            return None                 # a graph that the import refuses
        self.assertEqual(0, run.returncode, run.stderr)
        return [line.split("\t") for line in
                pathlib.Path(log).read_text().splitlines()]

    def look(self, events, target):
        self.assertEqual([], faults(events, target))
        at = next(i for i, e in enumerate(events) if e[2] == target)
        old, before, after = events[at][1], events[:at], events[at:]
        # Each file and directory was written in the traced way, and counts
        there = {old + p[len(target):] for p in [target, *(
            os.path.join(d, n) for d, ds, fs in os.walk(target)
            for n in ds + fs if not n.endswith(("-wal", "-shm")))]}
        self.assertLessEqual(there, {p for e in before for p in e[1:]})
        for path in there:
            names = {path} | {e[1] for e in before if e[2] == path}
            self.assertNotEqual([], faults([
                e for e in before if e[0] not in ("hand", "full")
                or e[1] not in names] + after, target), path)
        # Data that was only given to the drive isn't stored
        self.assertNotEqual([], faults([
            ["hand", *e[1:]] if e[0] == "full" else e
            for e in before] + after, target))
        return len(there)

    def each_graph(self, name, look):
        """Calls look with some imported graphs, and what the import did"""
        blobs = done = 0
        for seed in range(200):
            source = "%s/%s%d.g" % (self.root, name, seed)
            spec = generate.generate(seed)
            spec.write(source)
            new = source + ".new"
            events = self.events(new, "--import-node-files", source,
                                 "-e", "nid")
            if events is None:
                continue
            with self.subTest(seed):
                look(new, events)
            blobs += bool(os.listdir(new + "/blobs"))
            done += 1
            if done >= 6 and blobs >= 4:
                return
        self.fail("%d graphs, %d with files" % (done, blobs))

    def test_import_and_backup(self):
        def look(new, events):
            copy = new + ".copy"
            self.look(events, new)
            self.look(self.events("backup", new, copy), copy)
        self.each_graph("import", look)

    def test_edit(self):
        """One that stores data in files, in a graph that is there"""
        graph, source = self.root + "/edited", self.root + "/source"
        os.mkdir(source)
        for i in range(3):
            pathlib.Path(source, "file%d" % i).write_bytes(b"%d" % i * 3000)
        self.events("--new", "--sqlite", graph, "-e", "nid")
        events = self.events(graph, "-e", ":import " + source)
        self.assertEqual([], faults_of_edit(events, graph))
        files = [e[2] for e in events
                 if e[0] == "rename" and below(e[2], graph + "/blobs")]
        self.assertEqual(3, len(files))
        # Each of these needs its flush
        for path in {graph + "/blobs", graph + "/graph.sqlite3", *(
                os.path.dirname(f) for f in files), *(
                e[1] for e in events if e[2] in files)}:
            self.assertNotEqual([], faults_of_edit([
                e for e in events
                if e[0] not in ("hand", "full") or e[1] != path], graph), path)
        # Data that was only given to the drive isn't stored
        self.assertNotEqual([], faults_of_edit([
            ["hand", *e[1:]] if e[0] == "full" else e
            for e in events], graph))

    def test_rebuild_into(self):
        def look(old, _):
            new = old + ".rebuilt"
            self.look(self.events(
                "rebuild", old, "--into", new, *self.options("rebuild"),
                program="GRAPH_SYNCD_FOR_TESTS"), new)
        self.each_graph("rebuild", look)

    def options(self, device):
        """Without these, the program would ask the Keychain and launchd"""
        return ["--no-launchctl", *(
            part for name, whose in (
                ("config", device), ("keys-file", "all"),
                ("credentials-file", "all"))
            for part in (
                "--" + name, "%s/%s-%s.json" % (self.root, whose, name)))]

    def test_join(self):
        first, remote = self.root + "/first", self.root + "/remote"
        os.mkdir(remote)
        bucket = ["--endpoint", "file://" + remote, "--bucket", "b",
                  "--prefix", "p"]
        self.events("--new", "--sqlite", first, "-e", "nid")
        self.events("add", first, *bucket, *self.options("first"),
                    program="GRAPH_SYNCD_FOR_TESTS")
        service = subprocess.Popen(
            [os.environ["GRAPH_SYNCD_FOR_TESTS"], "run",
             *self.options("first")],
            stdout=subprocess.DEVNULL, stderr=subprocess.DEVNULL)
        try:
            for _ in range(300):
                if list(pathlib.Path(remote).rglob("*.seg")):
                    break
                time.sleep(0.1)
        finally:
            service.terminate()
            service.wait()
        for made in ("", "/x", "/x/y"):
            top = self.root + "/top" + made.replace("/", "-")
            os.mkdir(top)
            new = top + made + "/new"
            with self.subTest(new):
                events = self.events(
                    "join", new, *bucket, *self.options(os.path.basename(top)),
                    program="GRAPH_SYNCD_FOR_TESTS")
                self.assertTrue(os.path.exists(new + "/graph.sqlite3"))
                self.assertEqual([], faults_in_place(events, top))
                path = os.path.dirname(new)
                while below(path, top):
                    self.assertNotEqual([], faults_in_place([
                        e for e in events if e[0] not in ("hand", "full")
                        or e[1] != path], top), path)
                    path = os.path.dirname(path)
                self.assertNotEqual([], faults_in_place([
                    ["hand", *e[1:]] if e[0] == "full" else e
                    for e in events], top))


if __name__ == "__main__":
    unittest.main()
