#!/usr/bin/env python3
"""Whether a new graph is on stable storage before it gets its name.

An import of node files, a backup and a rebuild into a new directory build the
graph in a hidden directory and then rename it (docs/storage-sync-next/blobs.md,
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
import unittest

HERE = pathlib.Path(__file__).resolve().parent
sys.path.insert(0, str(HERE.parent / "import"))
import generate  # noqa: E402


def below(path, directory):
    return path == directory or path.startswith(directory + "/")


def faults(events, target):
    """What wasn't stored when the target got its name, and afterwards"""
    changed, given, found, renames = set(), set(), [], 0

    def moved(paths, old, new):
        return {new + p[len(old):] if below(p, old) else p for p in paths}

    for kind, path, new in events:
        above = os.path.dirname(path)
        if kind == "write":
            changed.add(path)
            given.discard(path)
        elif kind == "new":
            changed |= {path, above}
            given -= {path, above}
        elif kind == "gone":
            changed.discard(path)
            given.discard(path)
        elif kind in ("hand", "full"):
            if path in changed:
                changed.remove(path)
                given.add(path)
            if kind == "full":
                given.clear()
        elif kind == "rename":
            if new == target:
                renames += 1
                found += ["before its name: " + p[len(path):]
                          for p in sorted(changed | given) if below(p, path)]
            changed, given = moved(changed, path, new), moved(given, path, new)
            for directory in {above, os.path.dirname(new)}:
                changed.add(directory)
                given.discard(directory)
    if renames != 1:
        found.append("%d renames to the target" % renames)
    # The program may go on and open the graph
    if os.path.dirname(target) in changed | given:
        found.append("at the end: the directory above")
    return found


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

    def test_rebuild_into(self):
        # Without these, it would ask the Keychain and launchd.
        options = ["--no-launchctl", *(
            part for name in ("config", "keys-file", "credentials-file")
            for part in ("--" + name, "%s/%s.json" % (self.root, name)))]

        def look(old, _):
            new = old + ".rebuilt"
            self.look(self.events(
                "rebuild", old, "--into", new, *options,
                program="GRAPH_SYNCD_FOR_TESTS"), new)
        self.each_graph("rebuild", look)


if __name__ == "__main__":
    unittest.main()
