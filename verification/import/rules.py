"""What an import of a graph of node files has to give, worked out from
docs/storage-sync-next/imports-types-and-migration.md and the chapters that
it links to, and not from the importer.

System nodes and nodes of the source are named by their ids, and the others
by what they are: ("label", text), ("domain", text), ("kind", "image") and
("type", "image", "png").
"""
import collections
import datetime
import json
import pathlib
import re
import subprocess
import time
import unicodedata

ROOT_DIR = next(p for p in pathlib.Path(__file__).resolve().parents
                if (p / "shared" / "system-nodes.json").exists()
                and (p / "verification" / "graph_log.py").exists())
TABLE = json.loads((ROOT_DIR / "shared/system-nodes.json").read_text())
BY_NAME = {n["name"]: n["id"] for n in TABLE["nodes"]}
ROOT, ORIGIN = BY_NAME["system-nodes"], BY_NAME["origin"]
TAGS, URLS, HTTPS = (BY_NAME[n] for n in ("tags", "import-urls", "https"))
MIME, EXTENSIONS = BY_NAME["mime-types"], BY_NAME["file-extensions"]
DATES, HASHES = BY_NAME["import-dates"], BY_NAME["file-hashes"]
SEQUENCE, PLAIN = BY_NAME["sequence-ids"], BY_NAME["plain-labels"]
MEMBER = BY_NAME["."]
LISTS = ("favorites", "worse")
SYSTEM_LABELS = {n: BY_NAME[n] for n in (*LISTS, "description")}
FIXED_NODES = [n for n in TABLE["nodes"] if not n.get("nodeFilesOnly")]
FIXED_LABELS = {p["text"]: p["id"] for p in TABLE["plainLabels"]}
FIXED_DATA = {n["id"] for n in FIXED_NODES} | {
    n["description"]["id"] for n in FIXED_NODES if "description" in n}
FIXED = FIXED_DATA | set(FIXED_LABELS.values())
SHAPES = [r"[0-9]{4}\Z", r"[0-9]{2}\Z", r"[0-9]{2}\Z",
          r"[0-9]{2}:[0-9]{2}:[0-9]{2}\.[0-9]{12}\Z"]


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

def is_markdown_name(name):
    if re.match(r"[A-Za-z][A-Za-z0-9+.-]*://", name):
        name = re.split(r"[?#]", name)[0]
    return re.search(r"\.(md|markdown)\Z", name, re.I) is not None


SIGNS = {
    "heading": r"#{1,6} ",
    "link": r".*\[[^\]]*\]\([^)\s]+[^)]*\)",
    "bold": r".*\*\*[^\s*]([^*]*[^\s*])?\*\*",
    "table": r"(?=.*\|)\s*\|?\s*:?-+:?\s*(\|\s*:?-+:?\s*)*\|?\s*\Z",
    "task": r"\s*[-*+] \[[ xX]\]",
}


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
            text.append("")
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


def type_of(said, content, names):
    """The type, given what file(1) says"""
    if said not in ("text/plain", "application/octet-stream",
                    "inode/x-empty"):
        return said
    try:
        text = content.decode("utf-8")
    except UnicodeDecodeError:
        return said
    if "\0" in text:
        return said
    lines = re.split(r"\r?\n", text)
    full = [line for line in lines if line.strip()]
    if full and all(re.match(r"[A-Za-z][A-Za-z0-9+.-]*://\S+\Z", line)
                    for line in full):
        return "text/uri-list"
    if any(map(is_markdown_name, names)) or len(signs(lines)) > 1:
        return "text/markdown"
    return "text/plain"


# What a message has to name. Each part is a tuple of ways to write it.

Case = collections.namedtuple("Case", "code parts")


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

    def __init__(self, source, cut=False):
        """cut: whether times later than now are allowed"""
        self.source, self.cut, self.now = source, cut, time.time() * 1000
        self.dates()
        self.kept = [e for e in source.edges
                     if not self.left_out & {e[0], e[2]}]
        self.refuse()
        if not self.refusals:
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
        self.empty_days = set(self.days) - {s for s, _, _ in self.valid}
        self.left_out = {DATES, HASHES} | set(self.days)

    def refuse(self):
        src, cases, beside = self.source, [], []
        in_use = "nodes-left-out-in-use"
        bad = [d for ds in self.days.values() for d in ds if not exists(d)]
        for e in src.edges:
            s, t, o = e
            if "\0" in t:
                beside.append(edge_case("label-with-nul", e))
            if s == URLS and split_url(t) is None:
                cases.append(edge_case(in_use, e))
            elif not self.left_out & {s, o}:
                if "\0" in t:
                    cases.append(edge_case("label-with-nul", e))
            elif e in self.chain_edges:
                # What leads to a day that doesn't exist may be named
                if any(b.startswith(d) for d in self.days[o] for b in bad):
                    beside.append(edge_case(in_use, e))
            elif s not in (ROOT, SEQUENCE) and e not in self.valid and not (
                    s == HASHES and re.match(r"[0-9a-fA-F]{128}\Z", t)):
                cases.append(edge_case(in_use, e, *(
                    tuple(self.days[n]) for n in (s, o) if n in self.days)))
        has_data = set(src.data) | src.bad_data
        cases += [Case(in_use, (node_part(n), *(
            [tuple(self.days[n])] if n in self.days else [])))
            for n in self.left_out & has_data]
        self.future = {n: max(ts) for n, ts in self.times.items()
                       if n not in self.left_out and max(ts) > self.now}
        if not self.cut:
            cases += [Case("times-in-the-future", (node_part(n), (local(ms),)))
                      for n, ms in self.future.items()]
        cases += [Case("system-node-data", (node_part(n),))
                  for n in FIXED_DATA & has_data]
        cases += [Case("unknown-files", ((f, quoted(f)[1:-1]),))
                  for f in src.unknown_files]
        cases += [Case("unknown-fields", (node_part(n), (f, quoted(f))))
                  for n, f in src.unknown_fields]
        if src.damage:
            cases, beside = [Case("damaged-graph", ())], []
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
        for n in FIXED | src.nodes - self.left_out:
            self.node(n, self.times.get(n))
        self.system()
        self.tags = {o for s, _, o in self.kept if s == TAGS}
        self.lists = {o for _, t, o in self.kept if t in LISTS}
        kinds = {o for s, _, o in self.kept if s == MIME}
        members = self.tags | self.lists | {
            o for s, _, o in self.kept if s in kinds or s == EXTENSIONS}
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
        self.edge_count = len(became)
        self.data.update(src.data)

    def types(self):
        under, called = {}, {}
        for s, l, o in sorted(self.edges, key=repr):
            if type(o) is str:
                under.setdefault((s, l), []).append(o)
        for s, t, o in self.kept:
            called.setdefault(o, []).append(t)
        kinds = {o for s, _, o in self.edges if s == MIME}
        of_types = {o for s, _, o in self.edges if s in kinds}
        typed = {o for s, l, o in self.edges
                 if s in of_types and l == MEMBER}
        todo = sorted(set(self.source.data) - typed)
        for i in range(0, len(todo), 200):
            part = todo[i:i + 200]
            answers = subprocess.run(
                ["file", "-L", "--brief", "--mime-type",
                 *map(self.source.data_file, part)],
                capture_output=True, check=True).stdout.decode().split("\n")
            for n, said in zip(part, answers):
                k, t = type_of(said.strip(), self.source.data[n],
                               called.get(n, ())).split("/", 1)
                ks = under.get((MIME, plain(k)), [])
                kind = min(ks) if ks else ("kind", k)
                ts = [x for y in ks for x in under.get((y, plain(t)), [])]
                sub = min(ts) if ts else ("type", k, t)
                if not ts:
                    self.node(kind)
                    self.node(sub)
                    self.edge(MIME, plain(k), kind)
                    self.edge(kind, plain(t), sub)
                self.edge(sub, MEMBER, n)

    def report(self):
        """What the import has to say at the end"""
        self.said = list(self.orphans)
        tags = {}
        for s, t, o in self.kept:
            if s == TAGS:
                tags.setdefault(o, set()).add(nfc(t))
        has = {(tag, o) for s, l, o in self.edges if l == MEMBER
               for tag in tags.get(s, ())}
        for e in self.kept:
            s, t, o = e
            if t and s != URLS and (
                    any((tag, o) not in has for tag in tags[s])
                    if s in self.tags else
                    s in self.lists and (s, MEMBER, o) not in self.edges):
                self.said.append(edge_case("", e))
        self.counts = {
            "one with another": len(self.kept) - self.edge_count,
            "left-out links": sum(s in (ROOT, SEQUENCE) and o in self.left_out
                                  for s, _, o in self.source.edges),
            "empty dates": len(self.empty_days)}
        self.numbers = (len(self.source.nodes - self.left_out),
                        self.edge_count, len(self.source.data))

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
