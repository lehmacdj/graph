"""What an import of a graph of node files has to give. These are the rules,
written apart from the importer's code. The reasons are in
docs/storage-sync-next/imports-types-and-migration.md, "Importing node files".

System nodes and nodes of the source are named by their ids, and the others
by what they are: ("label", text), ("domain", text), ("kind", "image") and
("type", "image", "png").
"""
import collections
import copy
import datetime
import functools
import json
import os
import pathlib
import re
import subprocess
import time
import types
import unicodedata

ROOT_DIR = next(p for p in pathlib.Path(__file__).resolve().parents
                if (p / "shared" / "system-nodes.json").exists()
                and (p / "formalization" / "graph_log.py").exists())
TABLE = json.loads((ROOT_DIR / "shared/system-nodes.json").read_text())
BY_NAME = {n["name"]: n["id"] for n in TABLE["nodes"]}
ROOT, ORIGIN = BY_NAME["system-nodes"], BY_NAME["origin"]
TAGS, URLS, HTTPS = (BY_NAME[n] for n in ("tags", "import-urls", "https"))
MIME, EXTENSIONS = BY_NAME["mime-types"], BY_NAME["file-extensions"]
DATES, HASHES = BY_NAME["import-dates"], BY_NAME["file-hashes"]
SEQUENCE, PLAIN = BY_NAME["sequence-ids"], BY_NAME["plain-labels"]
MEMBER = BY_NAME["."]
KIND_OF = BY_NAME["kind-of"]
LISTS = ("favorites", "worse")
FILE_TYPES = {t["mime"]: (t.get("extensions", []), t.get("kindOf", []))
              for t in json.loads(
                  (ROOT_DIR / "shared/file-types.json").read_text())["types"]}
SYSTEM_LABELS = {n: BY_NAME[n] for n in (*LISTS, "description")}
FIXED_NODES = [n for n in TABLE["nodes"] if not n.get("nodeFilesOnly")]
FIXED_LABELS = {p["text"]: p["id"] for p in TABLE["plainLabels"]}
UNDER_ROOT = {n["name"]: n["id"] for n in FIXED_NODES
              if n.get("parent") == "system-nodes"}
TEXT_OF = {i: t for t, i in FIXED_LABELS.items()}
FIXED_DATA = {n["id"] for n in FIXED_NODES} | {
    n["description"]["id"] for n in FIXED_NODES if "description" in n}
FIXED = FIXED_DATA | set(FIXED_LABELS.values())
# The nodes of its own that a graph of node files has
OF_NODE_FILES = {BY_NAME[n] for n in (
    "system-nodes", "origin", "tags", "import-urls", "import-dates",
    "file-hashes", "historical-special-nodes", "sequence-ids", "mime-types",
    "file-extensions")}
NOT_IN_NODE_FILES = FIXED - OF_NODE_FILES
SHAPES = [r"[0-9]{4}\Z", r"[0-9]{2}\Z", r"[0-9]{2}\Z",
          r"[0-9]{2}:[0-9]{2}:[0-9]{2}\.[0-9]{12}\Z"]


@functools.lru_cache(maxsize=None)
def said_by_file_of(files):
    paths = [path for path, *_ in files]
    return subprocess.run(
        ["file", "-L", "--brief", "--mime-type", *paths],
        capture_output=True, check=True).stdout.decode().split("\n")


def said_by_file(paths):
    """What file(1) says of each. A large graph is judged up to 200 times."""
    states = [os.stat(path) for path in paths]
    return said_by_file_of(tuple(
        (str(path), s.st_ino, s.st_size, s.st_mtime_ns, s.st_ctime_ns)
        for path, s in zip(paths, states)))


def of_ge(edge):
    """Whether ge made this edge itself: a name of a system node, or a number
    that a node had before it had an id"""
    s, t, o = edge
    return s == ROOT and o in OF_NODE_FILES and BY_NAME.get(t) == o and (
        t != "sequence-ids") or s == SEQUENCE and bool(
            re.match(r"[0-9]+\Z", t))


def nfc(text):
    return unicodedata.normalize("NFC", text)


def plain(text):
    return FIXED_LABELS.get(nfc(text)) or ("label", nfc(text))


def split_url(url):
    """The domain and the rest, or None"""
    m = re.match(r"https?://([^/?#]+)/?(.*)\Z", url, re.S | re.I)
    if m and "@" not in m[1]:
        return nfc(m[1].lower()), nfc(m[2])


def day(y, m, d):
    """Days since 1970, or None. Python has no year 0000, but the calendar
    repeats after 400 years."""
    try:
        return datetime.date(int(y) or 400, int(m), int(d)).toordinal() - \
            datetime.date(1970, 1, 1).toordinal() - \
            (0 if int(y) else 146097)
    except ValueError:
        return None


def exists(date):
    """Whether there is such a year, month or day"""
    return day(*(date.split("-") + ["01", "01"])[:3]) is not None


def instant(y, m, d, time):
    """Milliseconds since 1970, rounded down, or None"""
    days, h, mi, s = day(y, m, d), *map(int, re.split("[:.]", time)[:3])
    if days is None or h > 23 or mi > 59 or s > 59:
        return None
    return ((days * 24 + h) * 60 + mi) * 60000 + s * 1000 + int(time[9:12])


def local(ms):
    return time.strftime("%Y-%m-%d %H:%M", time.localtime(ms / 1000))


# How ge writes a label in a listing

ESCAPES = {'"': '\\"', "\\": "\\\\", "\n": "\\n", "\r": "\\r", "\t": "\\t",
           "\0": "\\0"}
HIDDEN = ("Cc", "Cf", "Cn", "Co", "Cs", "Zl", "Zp")


def quoted(text):
    done, number = "", False
    for c in text:
        # A digit after a number would belong to it
        escape = ESCAPES.get(c)
        number = c == "\0" or not escape and (
            number and c in "0123456789" or unicodedata.category(c) in HIDDEN)
        done += escape or ("\\%d" % ord(c) if number else c)
    return '"%s"' % done


def shown(text):
    word = text not in ("", ".") and all(
        c in "-._'" or unicodedata.category(c)[0] in "LN" for c in text)
    return text if word else quoted(text)


# Types: "How a type is found"

def extension(name):
    if re.match(r"[A-Za-z][A-Za-z0-9+.-]*://", name):
        name = re.split(r"[?#]", name)[0].split("://", 1)[1]
        name = name.partition("/")[2]
    last = name.rsplit("/", 1)[-1]
    return last.rpartition(".")[2].lower() if "." in last else ""


SIGNS = {
    "heading": r"#{1,6} ",
    "link": r".*\[[^\]]*\]\([^)\s]+[^)]*\)",
    "bold": r".*\*\*[^\s*]([^*]*[^\s*])?\*\*",
    "table": r"(?=.*\|)\s*\|?\s*:?-+:?\s*(\|\s*:?-+:?\s*)*\|?\s*\Z",
    "task": r"\s*[-*+] \[[ xX]\]",
}


def lines_of(text):
    return [line[:-1] if line.endswith("\r") else line
            for line in text.split("\n")]


def signs(lines):
    """The different signs of Markdown outside fenced code"""
    found, fence, open_, text = set(), re.compile(r" {0,3}```"), None, []
    for i, line in enumerate(lines):
        if open_ is None and fence.match(line):
            open_ = i
        elif open_ is None:
            text.append(line)
        elif re.match(r" {0,3}```\s*\Z", line):
            found.add("fence")
            open_ = None
            text.append("-")        # fenced code ends a list
    if open_ is not None:
        text += lines[open_:]
    last, items = None, 0
    for line in text:
        found |= {k for k, sign in SIGNS.items() if re.match(sign, line)}
        if m := re.match(r"\s*(?:([-*+])|[0-9]+([.)])) ", line):
            kind = m[1] or m[2]
            last, items = kind, items + 1 if kind == last else 1
            if items > 1:
                found.add("list")
        elif line.strip() and not line.startswith("  "):
            last = None
    return found


def what_shows(said, content):
    """"empty", "bookmark", "text", "unknown", or the type of a known kind"""
    if not content:
        return "empty"
    try:
        text = content.decode("utf-8")
    except UnicodeDecodeError:
        text = "\0"
    if "\0" not in text and said != "application/pdf":
        full = [line for line in lines_of(text) if line.strip()]
        return "bookmark" if full and all(
            re.match(r"[A-Za-z][A-Za-z0-9+.-]*://\S+\Z", line)
            for line in full) else "text"
    if said.startswith("text/"):
        return "text"
    return "unknown" if said == "application/octet-stream" else said


def is_text(mimes):
    return any(m.startswith("text/") for m in mimes)


class Types:
    """The types that a graph has before the import adds any. A type is the
    id of its node, or its MIME type if it has no node yet."""

    def __init__(self, edges=()):
        kinds, self.at, self.mimes, self.under = {}, {}, {}, {}
        for s, l, o in edges:
            text = l[1] if type(l) is tuple else TEXT_OF.get(l)
            if text is None:            # a system label names no type
                continue
            if s == MIME:
                kinds.setdefault(o, []).append(text)
            elif s == EXTENSIONS and text:
                self.under.setdefault(text, set()).add(o)
        for s, l, o in edges:
            text = l[1] if type(l) is tuple else TEXT_OF.get(l)
            for k in kinds.get(s, ()) if text is not None else ():
                self.at.setdefault(k + "/" + text, set()).add(o)
                self.mimes.setdefault(o, set()).add(k + "/" + text)

    def general(self, t):
        """The MIME types of a type and of all that it is a kind of. No node
        of a node-file graph is a kind of another."""
        if t in self.mimes or "/" not in t:
            return self.mimes.get(t, set())
        found, todo = set(), [t]
        while todo:
            m = todo.pop()
            if m not in found:
                found.add(m)
                todo += [] if m in self.at else FILE_TYPES.get(m, ((), ()))[1]
                for n in self.at.get(m, ()):
                    found |= self.mimes[n]
        return found

    def node(self, mime):
        return min(self.at.get(mime, [mime]))

    def usable(self, t, shows, page):
        """page: whether the name is a URL, and the data HTML"""
        if self.mimes.get(t, {t}) == {"text/uri-list"} and shows == "text":
            return False
        text = is_text(self.general(t))
        if page and "text/html" not in self.general(t):
            return False
        return shows == "empty" or (
            text if shows == "text" else
            not text if shows == "unknown" else shows in self.general(t))

    def find(self, said, content, names):
        shows = what_shows(said, content)
        if shows == "bookmark":
            return self.node("text/uri-list")
        order = {m: i for i, m in enumerate(FILE_TYPES)}
        for name in sorted(names):
            ext = extension(name)
            page = said == "text/html" and "://" in name
            # An empty extension is none
            ts = [t for t in self.under.get(ext, ()) if ext] + [
                m for m, (exts, _) in FILE_TYPES.items()
                if ext in exts and m not in self.at]
            ts = [(min([order.get(m, 999) for m in self.mimes.get(t, [t])]
                       or [999]), t)
                  for t in ts if self.usable(t, shows, page)]
            if ts:
                return min(ts)[1]
        if shows == "text" and said not in (
                "text/plain", "text/csv", "message/rfc822") and is_text(
                self.general(self.node(said))):
            return self.node(said)
        if shows == "text":
            lines = lines_of(content.decode("utf-8", "replace"))
            return self.node("text/markdown" if len(signs(lines)) > 1
                             else "text/plain")
        return self.node({"empty": "text/plain", "unknown":
                          "application/octet-stream"}.get(shows, shows))


# What a message has to name. Each part is a tuple of ways to write it.

Case = collections.namedtuple("Case", "code parts")
COPIES = {"same": ("same", "identical"), "only": ("only",),
          "differs": ("differs", "differ", "different")}


def node_part(n):
    return ("@" + n, *{DATES: ["import-dates"],
                       HASHES: ["file-hashes"]}.get(n, []))


def edge_case(code, edge, *more):
    s, t, o = edge
    return Case(code, (node_part(s), (shown(t), quoted(t)), node_part(o),
                       *more))


def names(case, line):
    """Whether a line has every part, and those of an edge in their order"""
    found = [r"(?<!\w)(?:%s)(?!\w)" % "|".join(map(re.escape, part))
             for part in case.parts]
    if len(found) > 2:
        found[:3] = [".*".join(found[:3])]
    return all(re.search(f, line) for f in found)


class Expected:
    """refusals: what has to be refused, all of it at once. beside: what may
    be named beside that. Without refusals, nodes, edges, data, times and
    the report say what the result is."""

    def __init__(self, source, cut=False, settled=None):
        """cut: whether times later than now are allowed. settled: whether to
        work out the result; if not given, only if nothing is refused."""
        self.source, self.cut, self.now = source, cut, time.time() * 1000
        self.dates()
        self.kept = [e for e in source.edges
                     if not self.left_out & {e[0], e[2]}]
        self.refuse()
        if not self.refusals if settled is None else settled:
            self.build()
            self.types()
            self.report()

    def dates(self):
        out, self.days, self.times = {}, {}, {}
        for s, t, o in self.source.edges:
            out.setdefault(s, []).append((t, o))
        # Every chain of the right shapes, also if there is no such day
        chains, self.chain_edges = [((), DATES, ())], set()
        for shape in SHAPES[:3]:
            chains = [(ls + (t,), o, es + ((at, t, o),))
                      for ls, at, es in chains for t, o in out.get(at, ())
                      if re.match(shape, t)]
            for labels, at, edges in chains:
                self.days.setdefault(at, set()).add("-".join(labels))
                self.chain_edges.add(edges[-1])
        self.valid = set()
        for labels, at, edges in chains:
            for t, o in out.get(at, ()):
                if re.match(SHAPES[3], t) and (
                        ms := instant(*labels, t)) is not None:
                    self.times.setdefault(o, set()).add(ms)
                    self.valid.update(edges + ((at, t, o),))
        # A date that doesn't exist can lead to a day by another date of it
        used = {s for s, _, _ in self.valid}
        for labels, at, edges in reversed(chains):
            if at in used:
                used |= {s for s, _, _ in edges}
        self.empty_days = set(self.days) - used
        self.left_out = {DATES, HASHES} | set(self.days)
        # A system node that is used as a date stays, but not its edges
        self.gone = self.left_out - (OF_NODE_FILES - {DATES, HASHES})
        self.empty_days &= self.gone

    def times_without(self, system):
        """The times once no date edge leads to one of these nodes"""
        other = copy.copy(self)
        other.source = types.SimpleNamespace(edges=[
            e for e in self.source.edges
            if e[2] not in system or e not in self.chain_edges])
        other.dates()
        return other.times

    def refuse(self):
        src, cases, beside = self.source, [], []
        in_use = "nodes-left-out-in-use"
        # A system node that a date edge leads to: the case is that edge, since
        # the node's own edges and data can stay once it's gone
        system = set(self.days) & OF_NODE_FILES - {DATES, HASHES}
        self.as_date, self.moved = set(), []
        bad = [d for ds in self.days.values() for d in ds if not exists(d)]
        for e in src.edges:
            s, t, o = e
            dated = {s, o} & system
            if "\0" in t:
                beside.append(edge_case("label-with-nul", e))
            if s == ROOT and UNDER_ROOT.get(t, o) != o:
                cases.append(edge_case("system-name-in-use", e))
            no_url = s == URLS and split_url(t) is None
            if no_url and e in self.valid:
                # A time, as this node is a date too. ge may name it as well.
                beside.append(edge_case(in_use, e, tuple(self.days[s])))
            if no_url and e not in self.valid:
                cases.append(edge_case(in_use, e))
            elif any(d.count("-") == 2 and not exists(d)
                     for d in self.days.get(s, ())):
                # A day that has a date that exists as well has times
                if s in system:
                    self.as_date.add(s)
                elif e in self.valid:
                    cases.append(Case(in_use, (node_part(s), tuple(
                        d for d in self.days[s] if not exists(d)))))
                else:
                    # Asked about before it is known whether this edge stays
                    self.as_date |= {o} & system
                    self.moved.append(e)
                    cases.append(edge_case(in_use, e, *(
                        tuple(self.days[n]) for n in (s, o)
                        if n in self.days and n not in system)))
            elif not self.left_out & {s, o}:
                if "\0" in t:
                    cases.append(edge_case("label-with-nul", e))
            elif e in self.chain_edges:
                # What leads to a day that doesn't exist may be named
                if any(b.startswith(d) for d in self.days[o] for b in bad):
                    beside.append(edge_case(in_use, e))
            elif (s in self.days or not of_ge(e)) and (
                    e not in self.valid) and not (
                    s == HASHES and re.match(r"[0-9a-fA-F]{128}\Z", t)):
                if self.gone & {s, o} and not of_ge(e):
                    self.moved.append(e)
                    cases.append(edge_case(in_use, e, *(
                        tuple(self.days[n]) for n in (s, o)
                        if n in self.days and n not in system)))
                else:
                    self.as_date |= dated
        has_data = set(src.data) | src.bad_data
        cases += [Case(in_use, (node_part(n), *(
            [tuple(self.days[n])] if n in self.days else [])))
            for n in self.gone & has_data]
        self.as_date |= system & has_data
        for n in system:
            (cases if n in self.as_date else beside).append(Case(in_use, (
                node_part(n), ("is a system node",), tuple(self.days[n]))))
        # What a system node gives as a date goes with that
        times = self.times_without(self.as_date)
        self.future = {n: max(ts) for n, ts in times.items()
                       if n not in self.gone and max(ts) > self.now}
        if not self.cut:
            cases += [Case("times-in-the-future", (node_part(n), (local(ms),)))
                      for n, ms in self.future.items()]
        # Data goes with the node, if that is none of a graph of node files
        cases += [Case("system-node-data", (node_part(n),))
                  for n in OF_NODE_FILES & FIXED_DATA & has_data]
        cases += [Case("fixed-ids-in-use", (node_part(n),))
                  for n in src.nodes & NOT_IN_NODE_FILES]
        cases += [Case("data-without-node", ((o + ".data",), node_part(n)))
                  for o in src.orphans for n in src.nodes - set(src.data)
                  - src.bad_data - src.awaited() if o.lower() == n.lower()]
        cases += [Case("unreadable-files", ((f, quoted(f)[1:-1]),))
                  for f in src.unreadable]
        # These stop nothing, so no code may go with them
        beside += [Case("", ((f, quoted(f)[1:-1]),)) for f in src.copies]
        # ge has a hash of each file that it imported
        here = {o.lower() for o in src.orphans} | {
            f[:12].lower() for f in src.unreadable if f.endswith(".data")}
        cases += [Case("data-file-missing", (node_part(n),)) for n in {
            o for s, t, o in src.edges
            if s == HASHES and re.match(r"[0-9a-fA-F]{128}\Z", t)}
            - self.gone - has_data - src.awaited() if n.lower() not in here]
        cases += [Case("unknown-fields", (node_part(n), (f, quoted(f))))
                  for n, f in src.unknown_fields]
        if src.damage:
            # The rest of a node file that is missing, by which the damage may
            # be cured, while `fix` would remove the edges to the node
            cases, beside = [Case("damaged-graph", ())] + [
                Case("damaged-graph", ((f,),))
                for f in src.unreadable | set(src.copies)
                if ".json" in f and f.lstrip(".")[:12] not in src.nodes], [
                c for c in cases + beside
                if c.code in ("unreadable-files", "")] + [
                Case("", ((d[0],),)) for d in src.damage] + [
                Case("conflict-versions", ())
                for what in src.copies.values() if what != "same"]
        # Data is read last
        (beside if cases else cases).extend(
            Case("data-not-imported", (("@" + n, n + ".data"),))
            for n in src.bad_data if not src.damage)
        self.orphans = [Case("data-without-node", ((n,),))
                        for n in src.orphans]
        self.refusals, self.beside = cases, beside + self.orphans

    def build(self):
        src = self.source
        self.nodes, self.edges, self.data = set(), set(), {}
        # The times of the add-nodes; None is one without a time
        self.adds = {}
        for n in FIXED | src.nodes - self.gone:
            self.node(n, self.times.get(n))
        self.system()
        self.tags = {o for s, _, o in self.kept if s == TAGS}
        self.lists = {o for _, t, o in self.kept if t in LISTS}
        # An edge without a text names no type or extension, and neither does
        # one that gets a system label
        kinds = {o for s, t, o in self.kept
                 if s == MIME and t and t not in SYSTEM_LABELS}
        members = self.tags | self.lists | {
            o for s, t, o in self.kept if t and t not in SYSTEM_LABELS and (
                s in kinds or s == EXTENSIONS)}
        became = {}
        for s, t, o in self.kept:
            if s == URLS:
                domain, rest = split_url(t)
                self.node(("domain", domain))
                self.edge(HTTPS, plain(domain), ("domain", domain))
                new = ("domain", domain), plain(rest), o
            elif t in SYSTEM_LABELS:
                new = s, SYSTEM_LABELS[t], o
            elif t == "" and s in members:
                new = s, MEMBER, o
            else:
                new = s, plain(t), o
            self.edge(*new)
            became.setdefault(new, []).append((s, t, o))
        # What a named edge gives a tag to, or puts into a list, stays so
        self.added = {(s, MEMBER, o) for s, t, o in self.kept
                      if s in self.tags - {SEQUENCE} | self.lists
                      and s not in (URLS, TAGS)
                      and t not in SYSTEM_LABELS} - self.edges
        self.edges |= self.added
        self.edge_count = len(became)
        self.data.update(src.data)

    def types(self):
        called = {}
        for s, t, o in self.kept:
            called.setdefault(o, []).append(t)
        self.found = Types(self.edges)
        of_types = set(self.found.mimes).union(*self.found.under.values())
        # Nobody said the type of a file that an added edge leads to
        typed = {o for s, l, o in self.edges - self.added
                 if s in of_types and l == MEMBER}
        todo = sorted(set(self.source.data) - typed)
        kinds = {}
        for s, l, o in self.edges:
            if s == MIME:
                kinds.setdefault(l, []).append(o)
        for i in range(0, len(todo), 200):
            part = todo[i:i + 200]
            for n, said in zip(part, said_by_file(
                    [self.source.data_file(n) for n in part])):
                t = self.found.find(said.strip().lower(),
                                    self.source.data[n], called.get(n, ()))
                self.edge(self.type_node(t, kinds), MEMBER, n)

    def type_node(self, t, kinds):
        """The node of a type, made with all that the table says of it"""
        if "/" not in t:
            return t
        k, sub = t.split("/", 1)
        node = "type", k, sub
        if node not in self.nodes:
            kind = min(kinds.get(plain(k), [("kind", k)]))
            self.node(kind)
            self.node(node)
            self.edge(MIME, plain(k), kind)
            self.edge(kind, plain(sub), node)
            extensions, general = FILE_TYPES.get(t, ((), ()))
            for e in extensions:
                self.edge(EXTENSIONS, plain(e), node)
            for g in general:
                self.edge(node, KIND_OF, self.type_node(
                    self.found.node(g), kinds))
        return node

    def report(self):
        """What the import has to say at the end"""
        # The name "" of a tag becomes the label of members
        self.said = self.orphans + [
            Case("", (node_part(o),)) for s, t, o in self.kept
            if s == TAGS and t == "" and (s, MEMBER, o) in self.edges] + [
            edge_case("", e) for e in self.lost()]
        self.warned = [Case("", ((f, quoted(f)[1:-1]), *(
            [COPIES[what]] if what else [])))
            for f, what in self.source.copies.items()]
        self.said += self.warned
        self.counts = {
            "added": len(self.added),
            "one with another": len(self.kept) - self.edge_count,
            "left-out links": sum(of_ge(e) and e[2] in self.left_out
                                  for e in self.source.edges),
            "empty dates": len(self.empty_days),
            "left-out times": sum(len(self.times.get(n, ()))
                                  for n in self.gone)}
        self.numbers = (len(self.source.nodes - self.gone),
                        self.edge_count, len(self.source.data))

    def lost(self):
        """Edges that gave a tag or a place in a list, which the node doesn't
        have any more. Several nodes can stand for a tag or be a list."""
        same = {}
        for s, t, o in self.kept:
            if t in LISTS:
                same.setdefault((s, t), set()).add(o)
            # A graph of node files doesn't show these as tags
            if s == TAGS and o not in (SEQUENCE, URLS, HASHES):
                same.setdefault(nfc(t), set()).add(o)
        return [e for e in self.source.edges if e[2] not in self.gone and any(
            e[0] in ns and not any((n, MEMBER, e[2]) in self.edges
                                   for n in ns) for ns in same.values())]

    def node(self, n, times=None):
        self.nodes.add(n)
        self.adds.setdefault(n, collections.Counter(times or [None]))

    def edge(self, s, l, o):
        if type(l) is tuple:
            self.node(l)
            self.edges.add((PLAIN, l, l))
            self.data[l] = l[1].encode()
        self.edges.add((s, l, o))

    def system(self):
        for text, p in FIXED_LABELS.items():
            self.edges.add((PLAIN, p, p))
            self.data[p] = text.encode()
        for n in FIXED_NODES:
            if "parent" in n:
                self.edge(BY_NAME[n["parent"]], FIXED_LABELS[n["name"]],
                          n["id"])
            if n.get("indexed"):
                self.edge(BY_NAME["labels"], FIXED_LABELS[n["name"]],
                          n["id"])
            if "description" in n:
                d = n["description"]
                self.edge(n["id"], SYSTEM_LABELS["description"], d["id"])
                self.data[d["id"]] = d["text"].encode()
