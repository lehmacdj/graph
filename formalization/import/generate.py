"""Makes random graphs of node files from a seed. A graph is a Spec, which can
be made smaller piece by piece."""
import copy
import hashlib
import json
import os
import random
import shutil
import string

from rules import (BY_NAME, DATES, EXTENSIONS, FILE_TYPES, HASHES, LISTS,
                   MIME, NOT_IN_NODE_FILES, ORIGIN, ROOT, SEQUENCE, TAGS, URLS,
                   UNDER_ROOT)

SYSTEM = {n: BY_NAME[n] for n in (
    "origin", "tags", "import-urls", "historical-special-nodes",
    "mime-types", "file-extensions", "import-dates", "file-hashes")}
HISTORICAL = SYSTEM["historical-special-nodes"]
B62 = string.digits + string.ascii_letters
ACUTE, DOT_BELOW, DOT_ABOVE = chr(0x301), chr(0x323), chr(0x307)
TEXTS = [
    "a", "b", "c", "a", "b", "", "", ".", "..", "name", "merged-into",
    "favorites", "worse", "description", "tags", "https", "origin", "labels",
    "plain-labels", "member", "import-dates", "file-hashes", "Favorites",
    "\xe9", "e" + ACUTE, chr(0x212b), "A" + chr(0x30a), "\xc5", chr(0xfb01),
    "fi", chr(0xac00), chr(0x1100) + chr(0x1161), "a" + DOT_BELOW + DOT_ABOVE,
    "a" + DOT_ABOVE + DOT_BELOW, chr(0x344), chr(0x2126), chr(0x3a9),
    " ", " a", "a ", "\t", "a\nb", "a\r\nb", '"', "\\", "/", "a/b", "'",
    chr(0x200b), chr(0xfeff) + "a", "\xa0", chr(0x1f600), "\x01", "\x7f",
    chr(0x1f468) + chr(0x200d) + chr(0x1f469), chr(0x2028), chr(0xfffd),
    chr(0xffff), chr(0xe000), chr(0x202e) + "abc", chr(0xf73), chr(0x5d0),
    "2024", "12", "31", "12:00:00.000000000000", "0" * 128, "0", "-1",
    "notes.md", "README.MD", "x.markdown", "md", ".md", "a.md.txt",
    "https://example.com/a", "https://a.com/n.md?raw=1#top", "a?b.md",
    "https://a.com/get?f=n.md", "a.ts", "a.TS", "a.docx", "a.json", "a.yaml",
    "a.py", "a.html", "a.csv", "a.png", "a.jpg", "a.jpeg", "a.svg", "a.zip",
    "a.epub", "a.mp4", "a.m4a", "a.eml", "a.uri", "a.mine", "a.", "a.b/c",
    "https://a.com/r.json?x.png", "https://a.com/a.ts#t.md", "https://a.ts",
    "x" * 1023, "x" * 1024, "x" * 1025,
    "\xe9" * 512, "\xe9" * 513, ("e" + ACUTE) * 400, "y" * 5000, "image",
    "text", "plain", "png", "@000000000000", "#t", 'regex:"a"', "NULL"]
SCHEMES = ["https://"] * 4 + ["http://"] * 3 + ["HTTPS://", "Http://"]
DOMAINS = ["a.com", "a.com", "a.com", "A.com", "b.org", "a.com:8080",
           "127.0.0.1", "[::1]:80", "localhost", "a.com.", "b\xfccher.de",
           "B\xdcCHER.de", "bu" + chr(0x308) + "cher.de", "a b", "a_b", "[",
           "a\\b", ":", "%zz", "\n", '"', "a.com:x"]
RESTS = [
    "", "/", "/a", "", "/", "/a", "/a/b.png", "//a", "/a?q=1", "?q=1",
    "/?q=1", "#f", "/#f", "/%C3%A9", "/\xe9", "/e" + ACUTE, "/@user", "/a@b",
    "?u=a@b", "#@", "/a:b", "/n.md", "/n.md?raw=1", "/A", "/a/", "/a/../b",
    "/a%2Fb", "/" + "p" * 1100, "/a\\b", "/[x]", "/a?b?c#d#e", "/a b", "/%",
    "/https://b.org/x", "/a|b^c", "/\n", "/<x>"]
BAD_URLS = ["ftp://a.com/x", "https://u@a.com/x", "https://u:p@a.com/",
            "a.com", "", "https", "https://", "https:///x", "https:/a.com/x",
            "favorites", "file:///x", "mailto:a@b.com", "description",
            "//a.com/x", " https://a.com/x", "https:a.com", "http://?q",
            "HTTP://#", "https://@", "https://@a.com", "ahttps://a.com"]
CONTENTS = [
    b"", b"a", b"TODO", b"a", b"hello\n", b"\n", b" \n\t\n", b"\0", b"a\0b",
    b"\xff\xfe", b"caf\xe9", "\xe9".encode(), ("e" + ACUTE).encode(),
    b"\xef\xbb\xbfabc", b"\xed\xa0\x80", b"https://example.com/a",
    b"https://a.com\nhttps://b.com\n", b"see https://a.com",
    b"\x89PNG\r\n\x1a\n\0\0\0\rIHDR\0\0\0\x01\0\0\0\x01\x08\x06\0\0\0",
    b"GIF89a\x01\0\x01\0\0\0\0;", b"\xff\xd8\xff\xe0\0\x10JFIF\0\x01\x01\0",
    b"%PDF-1.4\n", b"PK\x03\x04\x14\0\0\0\0\0", b'{"a": 1}', b"[1, 2]",
    b"a,b,c\n1,2,3\n4,5,6\n", b"<html><body>x</body></html>",
    b'<?xml version="1.0"?><a/>', b"#!/bin/sh\necho a\n",
    b'<svg xmlns="http://www.w3.org/2000/svg"></svg>',
    b"x" * 1023, b"x" * 1024, b"x" * 1025, b"y\n" * 3000, b"\0" * 5000,
    b"Date: 2026-12-25\nmilk\n", b"From: a@b.c\nSubject: x\n\nhello\n",
    b"const a: number = 1\n", b"import os\nprint(os)\n", b"G@\0\x10" * 47,
    b"%PDF-1.4\n\0\n", b"{\\rtf1 a}", b"%!PS-Adobe-3.0\nshowpage\n",
    b"\x1f\x8b\x08\0\0\0\0\0\0\x03", b"bplist00\xd0",
    b"\0\0\0\x18ftypmp42\0\0\0\0mp42isom", b"ID3\x03\0\0\0\0\0\0"]
MARKDOWN = [
    "# T", "## a", "#a", "- a", "* b", "+ c", "1. a", "2. b", "- [ ] x",
    "- [x] y", "[a](b)", "![](i.png)", "**b**", "```", "```sh", "", "",
    "text", "| a | b |", "|---|---|", "---", "  more", "a b c",
    "https://a.com", "https://a.com/x y", "ftp://x"]
EXTENSIONS_USED = [
    "md", "jpg", "jpeg", "png", "ts", "docx", "zip", "json", "txt", "html",
    "mine", "csv", "svg", "m4a", "mp4", "py", "TS"]
NO_DAYS = [("2023", "02", "30"), ("2024", "02", "30"), ("2023", "02", "29"),
           ("2024", "04", "31"), ("1900", "02", "29"), ("2024", "06", "00"),
           ("2024", "13", "05"), ("2023", "00", "10")]


def text(r):
    if r.random() < .08:
        return "".join(r.choices(
            'ab.e\xe9 "/\\1\x01' + ACUTE + DOT_BELOW, k=r.randrange(9)))
    return r.choice(TEXTS)


def long_content(r):
    """More than ge reads at once, with what matters at the start, at the end
    or across the border of two pieces"""
    unit = r.choice([b"x", b"ab c ", b"a\nb\n", b"https://a.com/x\n",
                     b"\xc3\xa9", b"\xe2\x82\xac", b"\n", b"- a\n\n"])
    size = r.choice([32768, 65536, 65536, 131072, 200000])
    end = r.choice([b"", b"\0", b"\xff", b"\xc3", b"\n# T\n- a\n- b\n",
                    b"\n**b** [a](b)", b"\nhttps://a.com\r\n", b" ",
                    b"\n```\n# T\n**b**\n```", b"\n\xe2\x82"])
    start = r.choice([b"", b"", b"y", b"# T\n", b"```\n", b"https://",
                      b"**"])
    near = size + r.choice([-3, -2, -1, 0, 1, 2]) - len(start)
    return start + unit * max(1, near // len(unit)) + end


def content(r):
    x = r.random()
    if x < .06:
        return long_content(r)
    if x < .1:
        return bytes(r.choices(range(256), k=r.randrange(3000)))
    if x < .35:
        return r.choice(["\n", "\n", "\r\n"]).join(
            r.choices(MARKDOWN, k=r.randrange(1, 6))).encode()
    return r.choice(CONTENTS)


def clock(r):
    if r.random() < .3:
        return r.choice([
            "00:00:00.000000000000", "23:59:59.999999999999",
            "12:00:00.000999999999", "12:00:00.001000000000",
            "12:00:00.000000000001", "12:00:00.000500000000"])
    return "%02d:%02d:%02d.%012d" % (r.randrange(24), r.randrange(60),
                                     r.randrange(60), r.randrange(10 ** 12))


class Spec:
    def __init__(self, style=0):
        self.nodes = {ORIGIN}
        self.edges = {}         # (s, t, o): None
        self.data = {}
        self.only = []          # (edge, "out" or "in"): in one file only
        self.no_file = set()    # nodes whose file is missing
        self.files = {}         # other files, also in folders
        self.copies = []        # (name, of which file): the same bytes
        self.replaced = {}      # node -> the bytes of its file instead
        self.fields = []        # (node, name, of an edge)
        self.odd = []           # (what, name): what a file is at the end
        self.style = style

    def node(self, r):
        n = "".join(r.choices(B62, k=12))
        self.nodes.add(n)
        return n

    def edge(self, s, t, o):
        self.nodes.update((s, o))
        self.edges[s, t, o] = None

    def pieces(self):
        return [(k, x) for k, v in vars(self).items() if k != "style"
                for x in (sorted(v) if type(v) is set else v)]

    def without(self, pieces):
        new = copy.deepcopy(self)
        for kind, x in pieces:
            field = getattr(new, kind)
            if type(field) is dict:
                field.pop(x, None)
            elif x in field:
                field.remove(x)
        new.nodes.add(ORIGIN)
        has = new.nodes.__contains__
        new.edges = {e: None for e in new.edges if has(e[0]) and has(e[2])}
        new.only = [e for e in new.only if has(e[0][0]) and has(e[0][2])]
        new.data = {n: d for n, d in new.data.items() if has(n)}
        new.odd = [e for e in new.odd
                   if has(e[1][:12]) or e[1] in new.files]
        return new

    def write(self, path):
        os.mkdir(path)
        r = random.Random(self.style)
        lists = {(n, k): [] for n in self.nodes for k in ("out", "in")}
        for (s, t, o), side in [
                *((e, k) for e in self.edges for k in ("out", "in")),
                *self.only]:
            lists[(s, "out") if side == "out" else (o, "in")].append(
                {"t": t, "n": o if side == "out" else s})
        extra = {}
        for n, name, of_edge in self.fields:
            ends = lists.get((n, "out"), []) + lists.get((n, "in"), [])
            (r.choice(ends) if of_edge and ends else
             extra.setdefault(n, {}))[name] = r.choice([None, "x", [1], {}])
        for n in sorted(self.nodes - self.no_file):
            out, into = lists[n, "out"], lists[n, "in"]
            r.shuffle(out)
            if out and r.random() < .02:
                out.append(out[0])          # recorded twice
            node = {"id": n, "incoming": into, "outgoing": out,
                    **extra.get(n, {})}
            if r.random() < .2:
                node = dict(reversed(node.items()))
            with open(os.path.join(path, n + ".json"), "wb") as f:
                f.write(self.replaced.get(n) or json.dumps(
                    node, ensure_ascii=r.random() < .3,
                    indent=r.choice([None, None, 2])).encode() +
                    r.choice([b"", b"\n"]))
        for name, content in [*((n + ".data", x) for n, x in
                                self.data.items()), *self.files.items()]:
            full = os.path.join(path, name)
            os.makedirs(os.path.dirname(full), exist_ok=True)
            with open(full, "wb") as f:
                f.write(content)
        for name, original in self.copies:
            if os.path.isfile(os.path.join(path, original)):
                shutil.copyfile(os.path.join(path, original),
                                os.path.join(path, name))
        for what, name in self.odd:
            full = os.path.join(path, name)
            if os.path.isfile(full) and what == "unreadable":
                os.chmod(full, 0)
            elif os.path.isfile(full):
                os.remove(full)
                if what == "directory":
                    os.mkdir(full)
                elif what == "pipe":
                    os.mkfifo(full)
                else:
                    os.symlink("nowhere", full)


def dates(r, spec, users, count):
    """The date tree, with twins. Returns its nodes, by depth"""
    levels, at = ([], [], []), {(): DATES}
    # As on a device whose clock is behind: every time is later than now
    years = ["2031", "2040", "9999"] if r.random() < .05 else [
        "2025", "2024", "2023", "2000", "1999", "1970", "1969", "1900",
        "0001", "0000"] + ["2031", "9999"] * (r.random() < .1)

    def path(labels):
        for i in range(1, len(labels) + 1):
            if labels[:i] not in at or r.random() < .05:
                at[labels[:i]] = spec.node(r)
                levels[i - 1].append(at[labels[:i]])
                spec.edge(at[labels[:i - 1]], labels[i - 1], at[labels[:i]])
        return at[labels]
    for _ in range(count):
        d = path((r.choice(years), r.choice(["01", "12", "02", "06"]),
                  r.choice(["01", "28", "12"])))
        t = clock(r)
        for n in r.sample(users, min(len(users), r.choice([1, 1, 2, 4]))):
            spec.edge(d, t if r.random() < .5 else clock(r), n)
            if r.random() < .15:    # the same millisecond
                spec.edge(d, t[:12] + "%09d" % r.randrange(10 ** 9), n)
        if r.random() < .1:
            spec.edge(ROOT, text(r), d)
        if r.random() < .15:
            spec.edge(SEQUENCE, str(r.randrange(999)), r.choice(
                [*sum(levels, []), DATES, HASHES]))
    if r.random() < .3:             # days that lead to nothing
        path(r.choice(NO_DAYS + [("2019", "03", "04"), ("2024", "02", "29"),
                                 ("2024", "13"), ("2023", "13"), ("2025",)]))
    return levels


def refused(r, spec, users, levels):
    kind = r.choice([
        "date-edge", "date-edge", "date-data", "to-dates", "bad-day",
        "shape", "hash", "to-hash", "url", "url", "system-data", "nul",
        "bad-data", "field", "field", "file", "file", "file", "fixed",
        "capitals", "system-date"])
    n, days = r.choice(users), sum(levels, [])
    if kind == "date-edge" and days:
        x = r.choice(days)
        spec.edge(*r.choice([(x, text(r) + "!", n), (n, text(r), x)]))
    elif kind == "date-data" and days:
        x = r.choice(days + [DATES, HASHES])
        spec.data[x] = content(r)
        if r.random() < .4:         # a day that was created on some day
            spec.edge(r.choice(levels[2] or days), clock(r), x)
    elif kind == "to-dates":
        spec.edge(n, text(r), r.choice([DATES, HASHES]))
    elif kind == "bad-day":
        a, b, c = (spec.node(r) for _ in range(3))
        for s, t, o in zip((DATES, a, b), r.choice(NO_DAYS), (a, b, c)):
            spec.edge(s, t, o)
        spec.edge(c, clock(r), n)
    elif kind == "shape":
        at, t = r.choice([(DATES, "24"), (DATES, chr(0xff12) + "024")] + [
            (x, t) for x in levels[2] for t in (
                "12:00:00", "12:00:00.0000000000000", "24:00:00.000000000000",
                "12:60:00.000000000000", "1:00:00.000000000000",
                "23:59:60.000000000000", "12:00:00,000000000000", "")] + [
            (x, t) for x in levels[0] + levels[1] for t in ("1", "001", "")])
        spec.edge(at, t, n)
    elif kind == "hash":
        spec.edge(HASHES, r.choice(["0" * 127, "0" * 129, "g" * 128, ""]), n)
    elif kind == "to-hash":
        spec.edge(n, text(r), HASHES)
    elif kind == "url":
        spec.edge(URLS, r.choice(BAD_URLS), n)
    elif kind == "system-data":
        spec.data[r.choice([ORIGIN, ROOT, TAGS, URLS, MIME, SEQUENCE,
                            HISTORICAL, EXTENSIONS])] = content(r)
    elif kind == "nul":
        spec.edge(n, r.choice(["\0", "a\0", "\0" "1"]), r.choice(users))
    elif kind == "bad-data" and n != ORIGIN:
        spec.data[n] = b"x"
        spec.odd.append((r.choice(["directory", "dangling", "unreadable"]),
                         n + ".data"))
    elif kind == "fixed":
        x = r.choice(sorted(NOT_IN_NODE_FILES))
        spec.edge(*r.choice([(n, text(r), x), (x, text(r), n)]))
        if r.random() < .3:
            spec.data[x] = content(r)
    elif kind == "capitals":        # also of nodes that have data
        other = "".join(c.swapcase() if r.random() < .5 else c for c in n)
        if other != n:
            spec.files[other + ".data"] = content(r)
    elif kind == "system-date":
        x = r.choice([ROOT, SEQUENCE, ORIGIN, TAGS, URLS, HISTORICAL])
        spec.edge(DATES, r.choice(["2025", "2024", "x"]), x)
    elif kind == "field":
        spec.fields.append((n, r.choice(["title", "note", "N", "a b", "", '"',
                                         "\xe9"]), r.random() < .5))
    elif kind == "file":
        lost = "".join(r.choices(B62, k=12))
        spec.files[r.choice([
            n + " 2.json", n + " 2.data", "." + n + ".data.icloud",
            "." + lost + ".json.icloud", "notes.txt", "short.json",
            n + ".json.unparsable", n + ".json~", n + ".jpg", n + ".DATA",
            n + ".data.tmp", "x" + n + ".data", "b\xfc.txt", ".hidden",
            "a\nb"])] = content(r)
    spec.nodes.update(spec.data)


def not_known(r, spec, users):
    """Files that the import leaves out, and now and then one that belongs to
    a node and can't be read"""
    n = r.choice(users)
    lost = "".join(r.choices(B62, k=12))
    kind = r.choice(["copy", "copy", "same", "same", "only", "hidden",
                     "hidden", "folder", "link", "name", "stops"])
    if kind == "copy":
        spec.files[n + r.choice([" 2", " 3", " 12"]) + r.choice(
            [".data", ".json"])] = content(r)
    elif kind == "same":
        end = r.choice([".data", ".json"])
        spec.copies.append((n + " 2" + end, n + end))
    elif kind == "only":
        spec.files[lost + " 2" + r.choice([".data", ".json"])] = content(r)
    elif kind == "hidden":
        spec.files[r.choice([
            ".gitignore", ".git/HEAD", ".localized", ".DS_Store",
            ".old/%s.data" % n, "._%s.data" % n, ".photo.jpg.icloud",
            n + ".json.unparsable", ".%s.json.unparsable-2.icloud" % n,
            ".%s 2.data.icloud" % n])] = content(r)
    elif kind == "folder":
        spec.files[r.choice(["photos/a.jpg", "older/%s.data" % n,
                             n + " notes/x"])] = content(r)
    elif kind == "link":
        spec.files["a-link"] = b""
        spec.odd.append(("dangling", "a-link"))
    elif kind == "name":
        spec.files[r.choice(["notes.txt", n + ".jpg", "my notes",
                             "it's.txt",
                             "b\xfc.txt", n + ".data.tmp"])] = content(r)
    elif r.random() < .5:
        spec.files[".%s.%s.icloud" % (r.choice([n, lost]), r.choice(
            ["data", "json"]))] = b"x"
    else:
        name = r.choice([n if n != ORIGIN else lost, lost]) + ".data"
        spec.data.pop(name[:12], None)
        spec.files[name] = b"x"
        spec.odd.append((r.choice(["directory", "dangling", "pipe"]), name))


def damage(r, spec, users):
    kind = r.choice(["one-sided", "one-sided", "no-file", "other-id", "bytes",
                     "bytes", "origin", "left-over", "odd"])
    n = r.choice(users)
    if kind == "one-sided":
        for _ in range(r.choice([1, 2, 5])):
            spec.only.append(((r.choice(users), text(r) + "?", n),
                              r.choice(["out", "in"])))
    elif kind == "no-file":
        spec.edge(ORIGIN, "lost", n)
        spec.no_file.add(n)
    elif kind == "other-id":
        spec.replaced[n] = json.dumps({
            "id": "".join(r.choices(B62, k=12)), "incoming": [],
            "outgoing": []}).encode()
    elif kind == "bytes":
        start = b'{"id":"' + n.encode() + b'","incoming":['
        spec.replaced[n] = r.choice([
            b" ", b"[]", b"null", b"{}", b"12", start + b'{"t',
            start + b'],"outgoing":[],"x":"\xff"}'])
    elif kind == "origin":
        spec.no_file.add(ORIGIN)
        spec.edge(ORIGIN, "a", n)
    elif kind == "left-over":
        spec.files["".join(r.choices(B62, k=12)) + ".json.unparsable"] = b"{"
    else:
        spec.odd.append((r.choice(["directory", "dangling", "unreadable"]),
                         n + ".json"))


def types(r, spec, files):
    """Types and extensions made by hand, with twins of the top level"""
    every = []
    for _ in range(r.choice([1, 2, 4, 8])):
        kind, t = spec.node(r), spec.node(r)
        mime = r.choice(["text/plain", "text/plain", "text/x-mine",
                         "application/json", "application/json",
                         "image/png", "video/x-mine", *r.sample(
                             sorted(FILE_TYPES), 3)]).split("/")
        spec.edge(MIME, mime[0], kind)
        if r.random() < .8:
            spec.edge(kind, mime[1], t)
            every.append(t)
            if r.random() < .3:         # one more name
                spec.edge(kind, r.choice(["x-mine", "plain", "png",
                                            "json", "x-lua"]), t)
            if r.random() < .4:
                spec.edge(EXTENSIONS, r.choice(EXTENSIONS_USED), t)
    for _ in range(r.randrange(4)):
        spec.edge(EXTENSIONS, r.choice(EXTENSIONS_USED), x := spec.node(r))
        every.append(x)
    if r.random() < .4:             # above types that have no node
        mime = r.choice([g for _, gs in FILE_TYPES.values() for g in gs
                         if FILE_TYPES[g][1]]).split("/")
        spec.edge(MIME, mime[0], kind := spec.node(r))
        spec.edge(kind, mime[1], t := spec.node(r))
        every.append(t)
        below = [e for es, gs in FILE_TYPES.values() for e in es
                 if "/".join(mime) in gs]
        for n in r.sample(files, min(len(files), 3)):
            spec.edge(ORIGIN, "b." + r.choice(below), n)
    every = every or [spec.node(r)]
    if r.random() < .2:
        spec.edge(TAGS, "x", r.choice(every))
    for n in files:
        if r.random() < .4:
            spec.edge(ORIGIN, "a." + r.choice(EXTENSIONS_USED), n)
        for _ in range(r.choice([0, 0, 1, 2])):
            spec.edge(r.choice(every), "" if r.random() < .8 else text(r), n)


def generate(seed, size=None):
    """size: a graph with so many nodes of the user's and nothing refused"""
    r = random.Random(seed)
    spec = Spec(r.randrange(10 ** 9))
    old = r.random()                # an older ge didn't make all of them
    for name, n in SYSTEM.items():
        if old < .85 or old < .95 and r.random() < .6:
            spec.edge(ROOT, name, n)
    if old < .85:
        spec.edge(HISTORICAL, "sequence-ids", SEQUENCE)
    users = [ORIGIN] + [spec.node(r) for _ in range(
        size or r.choice([1, 2, 3, 5, 8, 14]))]
    times = size // 100 if size else 1

    def some():
        return r.choice(users)
    for _ in range(r.randrange(3 * len(users))):
        spec.edge(some(), text(r), some())
    levels = [], [], []
    if r.random() < .8:
        levels = dates(r, spec, users, r.choice([1, 1, 2, 3, 6]) * times)
    for parent, count in ("tag", [0, 0, 1, 3]), ("list", [0, 0, 1, 2]):
        for _ in range(r.choice(count) * times):
            t = some() if r.random() < .3 else spec.node(r)
            spec.edge(*((TAGS, text(r)) if parent == "tag" else
                        (some(), r.choice(LISTS))), t)
            for _ in range(r.randrange(4)):
                spec.edge(t, "" if r.random() < .8 else text(r), some())
    if r.random() < .3:
        spec.edge(some(), "description", x := spec.node(r))
        spec.data[x] = content(r)
    skip = {*sum(levels, []), *SYSTEM.values(), SEQUENCE, ROOT}
    files = [n for n in sorted(spec.nodes - skip) if r.random() < .4]
    for n in files:
        spec.data[n] = content(r)
        if r.random() < .5:
            h = hashlib.sha512(spec.data[n]).hexdigest()
            spec.edge(HASHES, r.choice([h, h, h.upper(), "0" * 128]), n)
    for _ in range(r.choice([0, 0, 1, 2, 5]) * times):
        n, url = some(), r.choice(DOMAINS) + r.choice(RESTS)
        for _ in range(r.choice([1, 1, 2])):
            spec.edge(URLS, r.choice(SCHEMES) + url, n)
    if r.random() < .4:
        types(r, spec, files)
    if r.random() < .15:            # a year, month or day with two parents
        above, below = r.choice([([DATES], levels[0]),
                                 (levels[0], levels[1]),
                                 (levels[1], levels[2])])
        if above and below:
            spec.edge(r.choice(above), r.choice(["2022", "01", "03", "31"]),
                      r.choice(below))
    if r.random() < .25:
        spec.edge(HISTORICAL, text(r), some())
        for i in range(r.randrange(4)):
            spec.edge(SEQUENCE, str(i), some())
    if r.random() < .15:
        spec.edge(r.choice([ROOT, SEQUENCE, EXTENSIONS, TAGS]), text(r),
                  some())
    for _ in range(r.choice([0, 0, 0, 0, 1, 2])):
        spec.edge(ROOT, r.choice([text(r), *SYSTEM]), some())
    if r.random() < .1:
        spec.edge(some(), text(r), r.choice([ROOT, SEQUENCE, TAGS, URLS]))
    if r.random() < .15:            # a list that is something else as well
        t = r.choice([*SYSTEM.values(), ROOT, SEQUENCE, *sorted(spec.nodes)])
        spec.edge(some(), r.choice(LISTS), t)
        spec.edge(t, "" if r.random() < .4 else text(r), some())
    if r.random() < .15:            # data without a node
        spec.files["".join(r.choices(B62, k=12)) + ".data"] = content(r)
    if r.random() < .1:
        spec.files[".DS_Store"] = b"x"
    if not size and r.random() < .35:
        for _ in range(r.choice([1, 1, 2, 4])):
            refused(r, spec, users, levels)
    if not size and r.random() < .1:
        for _ in range(r.choice([1, 1, 2])):
            damage(r, spec, users[1:])
    # With its own numbers, so that the seeds keep their graphs
    names = random.Random("names %s" % seed)
    if not size and names.random() < .1:
        spec.edge(ROOT, names.choice(sorted(UNDER_ROOT)),
                  names.choice(users))
    if not size and levels[1] and names.random() < .04:
        # A system node as a day that gives times. In the listings, edges out
        # of import-urls and tags mean something else as well.
        day = names.choice(sorted(
            {*SYSTEM.values()} - {DATES, HASHES, URLS, TAGS}))
        spec.edge(names.choice(levels[1]), "0%d" % names.randrange(1, 9), day)
        for _ in range(names.choice([1, 2])):
            spec.edge(day, clock(names), names.choice(users))
    for n in sorted(spec.no_file):  # what is missing has another name
        if names.random() < .5:
            spec.files[".%s.json.icloud" % n] = b"x"
        if names.random() < .5:
            spec.files[n + " 2.json"] = json.dumps(
                {"id": n, "incoming": [], "outgoing": []}).encode()
    if not size and names.random() < .25:
        for _ in range(names.choice([1, 1, 2, 3])):
            not_known(names, spec, users)
    if not size and names.random() < .08:    # data that is not there
        for n in names.sample(users, min(len(users), names.choice([1, 2]))):
            spec.edge(HASHES, "%0128x" % names.randrange(16 ** 128), n)
    if size:
        spec.edges = {(s, t, o): None for s, t, o in spec.edges
                      if s != ROOT or UNDER_ROOT.get(t, o) == o}
    return spec
