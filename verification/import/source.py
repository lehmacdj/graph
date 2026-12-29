"""Reads a graph of node files, as cli/docs/damaged-graphs.md and the files
themselves describe it. Shares no code with ge."""
import json
import os
import re
import stat

ORIGIN = "000000000000"
FILE = re.compile(r"([0-9A-Za-z]{12})\.(json|data)\Z")
KEPT = re.compile(r"([0-9A-Za-z]{12})\.json\.unparsable(-[0-9]+)?\Z")
# What iCloud Drive makes: a stand-in for a file that isn't downloaded, and a
# second version of one
PLACEHOLDER = re.compile(r"\.([0-9A-Za-z]{12})\.(json|data)\.icloud\Z")
# What macOS puts into directories
OF_MACOS = re.compile(
    r"\._|(\.DS_Store|\.localized|Icon\r|\.Spotlight-V100|\.Trashes|"
    r"\.fseventsd|\.TemporaryItems|\.DocumentRevisions-V100)\Z")
COPY = re.compile(
    r"([0-9A-Za-z]{12}) (?:[2-9]|[1-9][0-9]+)(\.(?:json|data))\Z")


class Source:
    def __init__(self, path):
        self.path = path
        self.nodes, self.data = set(), {}
        self.damage = []            # what a message has to name, for each
        self.orphans = set()        # data files without a node file
        self.bad_data = set()       # nodes whose data can't be read
        self.unreadable = set()     # files of a node that are no files
        self.skipped = set()        # not of a node, nor a conflict copy
        self.copies = {}            # conflict copy -> what it is, if known
        self.unknown_fields = set()
        out, into, data = {}, {}, set()
        names = sorted(os.listdir(path))
        for name in names:
            m = FILE.match(name)
            # A directory or a broken link isn't a data file either
            if not m or m[2] == "data" and not os.path.isfile(
                    os.path.join(path, name)):
                if m or PLACEHOLDER.match(name):
                    self.unreadable.add(name)
                elif not self.compare_copy(name):
                    self.skipped.add(name)
            elif m[2] == "data":
                data.add(m[1])
            else:
                self.nodes.add(m[1])
                self.read_node(m[1], name, out, into)
        self.damage += [(name,) for name in names if (m := KEPT.match(name))
                        and m[1] not in self.nodes]
        if ORIGIN not in self.nodes:
            self.damage.append((ORIGIN,))
        a = {(s, t, o) for s, es in out.items() for t, o in es}
        b = {(s, t, o) for o, es in into.items() for t, s in es}
        for e in a ^ b:
            other = e[2] if e in a else e[0]
            if other not in self.nodes or other in out:
                self.damage.append(e)       # else its file is the damage
        self.edges = a | b
        self.orphans = data - self.nodes
        for n in data & self.nodes:
            try:
                with open(self.data_file(n), "rb") as f:
                    self.data[n] = f.read()
            except OSError:
                self.bad_data.add(n)

    def awaited(self):
        """The nodes whose data iCloud hasn't downloaded"""
        return {m[1] for f in self.unreadable
                if (m := PLACEHOLDER.match(f)) and m[2] == "data"}

    def others(self):
        """The copies that fix kept, and the files that ge doesn't know, each
        with whether iCloud hasn't downloaded it"""
        kept, unknown = [], []
        for f in self.skipped:
            away = f.startswith(".") and f.endswith(".icloud") and len(f) > 8
            name = f[1:-7] if away else f
            if not OF_MACOS.match(name):
                (kept if KEPT.match(name) else unknown).append((name, away))
        return kept, unknown

    def compare_copy(self, name):
        """Whether it is a conflict copy"""
        full, m = os.path.join(self.path, name), COPY.match(name)
        if not m or not os.path.isfile(full):
            return False
        original = os.path.join(self.path, m[1] + m[2])
        # Its exact name, as the disk may not tell capitals apart
        if m[1] + m[2] not in os.listdir(self.path) or \
                not os.path.isfile(original):
            self.copies[name] = "only"
            return True
        try:
            with open(full, "rb") as a, open(original, "rb") as b:
                self.copies[name] = "same" if a.read() == b.read() \
                    else "differs"
        except OSError:
            self.copies[name] = None
        return True

    def data_file(self, n):
        return os.path.join(self.path, n + ".data")

    def read_node(self, n, name, out, into):
        try:
            with open(os.path.join(self.path, name), "rb") as f:
                node = json.loads(f.read().decode("utf-8"))
            ends = [{(e["t"], e["n"]) for e in node[k]}
                    for k in ("outgoing", "incoming")]
            if any(type(t) is not str for t, _ in ends[0] | ends[1]):
                raise ValueError("a label")
            fields = set(node) - {"id", "outgoing", "incoming"}
            for e in node["outgoing"] + node["incoming"]:
                fields |= set(e) - {"t", "n"}
            own = node["id"]
        except (OSError, ValueError, KeyError, TypeError):
            self.damage.append((name,))
            return
        if own != n:
            self.damage.append((name, own))
            return
        self.unknown_fields |= {(n, f) for f in fields}
        out[n], into[n] = ends


def snapshot(path):
    """What an import may not change"""
    found = {}
    for root, dirs, names in os.walk(path):
        for name in dirs + names:
            full = os.path.join(root, name)
            s = os.lstat(full)
            content = None
            if stat.S_ISREG(s.st_mode) and s.st_mode & 0o400:
                with open(full, "rb") as f:
                    content = f.read()
            found[full] = (s.st_mode, s.st_size, s.st_mtime_ns, s.st_ino,
                           content)
    return found
