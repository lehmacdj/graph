#!/usr/bin/env python3
"""Imports graphs of node files with ge, and compares with the rules.

check.py [--ge PATH] FIRST COUNT [WORKERS]   random graphs, by their seeds
check.py [--ge PATH] reduce SEED [TEXT]      a small graph with a difference
check.py [--ge PATH] cases                   targets, changes, interruptions
check.py [--ge PATH] big [NODES]             a large graph, with time taken
"""
import collections
import json
import multiprocessing
import os
import random
import re
import select
import shutil
import signal
import sqlite3
import subprocess
import sys
import tempfile
import time

import generate
import result
import rules
import settle
import source

COLOUR = re.compile("\x1b\\[[0-9;]*m")
STRING = r'"(?:\\.|[^"\\])*"'
ENTRY = re.compile(
    r'((?:[^\s"]|%s)+) @(\w{12})((?:\s+#(?:%s|[^\s,"]+),?)*)'
    r"(?:\s+(\S+ \d\d:\d\d|now(?! @))\N{BULLET}?(?: \[\+\d+\])?)?\s*"
    % (STRING, STRING))
TAMPER = [
    "DELETE FROM edge WHERE idx = (SELECT max(idx) FROM edge)",
    "UPDATE edge SET o = 'PLANTED00000' WHERE idx = "
    "(SELECT max(idx) FROM edge)",
    "DELETE FROM node WHERE idx = (SELECT max(idx) FROM node)",
    "UPDATE node_time SET created_wall = coalesce(created_wall, 0) + 1 "
    "WHERE n = '000000000000'",
    "UPDATE data SET inline = CAST(inline || x'01' AS BLOB) WHERE idx = "
    "(SELECT max(idx) FROM data WHERE inline IS NOT NULL)"]


def environment(path=""):
    return {**os.environ, "XDG_DATA_HOME": os.environ["CHECK_HISTORY"],
            "TERM": "dumb", "PATH": path + os.environ["PATH"]}


def ge(*args, path="", **options):
    """The exit code, the output and the messages"""
    env = environment(path)
    for _ in range(4):
        r = subprocess.run([os.environ["GE"], *args], env=env,
                           stdin=subprocess.DEVNULL, capture_output=True,
                           **options)
        if r.returncode != -signal.SIGKILL:     # by file coordination
            break
        time.sleep(.3)
    return r.returncode, r.stdout, COLOUR.sub("", r.stderr.decode(
        "utf-8", "replace"))


def run_import(folder, *more, name="out", **options):
    return ge(folder + "/" + name, "--import-node-files", folder + "/s.g",
              *more, "-e", "nid", **options)


def converse(folder, answer, name="out"):
    """An import that is asked at a terminal, while its messages go through a
    pipe, as with tee. answer gives what to type, or None to end the input.
    Returns the exit code and the messages."""
    for _ in range(4):
        ours, its = os.openpty()
        p = subprocess.Popen(
            [os.environ["GE"], folder + "/" + name, "--import-node-files",
             folder + "/s.g", "-e", "nid"], env=environment(), stdin=its,
            stdout=subprocess.DEVNULL, stderr=subprocess.PIPE)
        os.close(its)
        said, at = b"", 0
        while part := os.read(p.stderr.fileno(), 65536):
            said += part
            if said.endswith(b"\n> "):
                text = answer(said[at:].decode())
                at = len(said)
                os.write(ours, b"\x04" if text is None else
                         text.encode() + b"\n")
            while select.select([ours], [], [], 0)[0] and os.read(ours, 4096):
                pass        # what is typed is shown
        code = p.wait()
        p.stderr.close()
        os.close(ours)
        if code != -signal.SIGKILL:     # by file coordination
            break
    return code, COLOUR.sub("", said.decode())


class Answers:
    """Answers each question by one of three plans: what Enter does, unless
    that doesn't go on; leaving out; or a decision for each case"""

    def __init__(self, plan, seed):
        self.plan, self.random = plan, random.Random(seed)
        self.whole, self.single, self.kind = {}, {}, None
        self.repaired, self.problems, self.asked = False, [], 0

    def __call__(self, text):
        choices = dict(re.findall(r"^  (Enter|\w) +(\S.*)$", text, re.M))
        lines = [line for line in text.split("\n") if line]
        head = next((i for i, line in enumerate(lines)
                     if re.match("Question|The graph|Ready|\\d+ of", line)), 0)
        shown = [line for line in lines[head:] if not re.match(
            r"  (Enter|\w) +\S|  \(|> ", line)]
        # a title, two cases, what helps against them, a repair, and with
        # copies of missing files three of these and how many more there are.
        # A download has a second line: how to do it, and to wait for it, or
        # beside damage how to do it, and the repair.
        most = 9 if " may be the missing " in text else 4 + (
            "brctl download" in text)
        # and that what is missing may still be coming
        most += "The graph is damaged" in text
        # ten nodes and how many more there are, instead of two
        most += 9 * ("(data-file-missing)" in lines[head])
        if len(shown) > most and \
                not re.match("Ready|Question .* small", lines[head]):
            self.problems.append("LONG question: " + text)
        if self.asked > 5000:
            return None
        self.asked += 1
        if m := re.search(r"^\d+ of \d+: (.*)", text, re.M):
            keep = self.random.random() < .5
            key = "".join(re.findall(r"(\w{12})\.data for @(\w{12})", m[1])[0]
                          ) if self.kind != "in use" else re.search(
                              r"@(\w{12}): ", m[1])[1]
            self.single[self.kind, key] = keep
            return "l" if not keep else "" if "Enter" in choices else "k"
        title = lines[head] if lines else ""
        self.kind = "in use" if "(nodes-left-out-in-use)" in title else \
            "in doubt" if " to match data files " in title else \
            "capitals" if "(data-without-node)" in title else "other"
        goes_on = not re.match("stop|look again", choices.get("Enter", ""))
        other = next((x for x in "wclr" if x in choices), None)
        if "The graph is damaged" in text:
            self.repaired = other is not None
            return other
        if self.plan == "singly" and "1" in choices:
            return "1"
        if goes_on and (self.plan == "keep" or not other):
            self.whole[self.kind] = True
            return ""
        if "1" in choices and self.plan == "keep":
            return "1"
        self.whole[self.kind] = False
        return other

    def keeps(self, kind, what):
        if (kind, what) in self.single:
            return self.single[kind, what]
        return self.whole.get(kind, True)


def check_named(said, must):
    """Each case is on a line"""
    lines = said.splitlines()
    for case in must:
        if not any(rules.names(case, line) for line in lines):
            yield "NOT NAMED %s: %r" % (case.code, case.parts)


def check_skipped(want, said):
    damage = {d[0] for d in want.source.damage}
    for f in want.source.skipped - damage:
        if source.KEPT.match(f):        # the damage may be about it
            continue
        if any(re.search(r"(?<!\w)%s(?!\w)" % re.escape(name), said)
               for name in (f, rules.quoted(f)[1:-1])):
            yield "NAMED a file to skip: %r: %s" % (f, said)


def check_refusal(want, said, src):
    """What an import without a terminal says: each kind with its number"""
    found = dict((code, (int(n), line)) for line, n, code in re.findall(
        r"^(- (\d+) .*?\(([a-z]+(?:-[a-z]+)+)\).*)$", said, re.M))
    codes = set(re.findall(r"\(([a-z]+(?:-[a-z]+)+)\)", said))
    for code in {c.code for c in want.refusals} - codes:
        yield "NOT REFUSED %s: only %s" % (code, sorted(codes))
    for code in codes - {c.code for c in want.refusals + want.beside}:
        yield "REFUSED WRONGLY %s: %s" % (code, said)
    for code in ("system-node-data", "times-in-the-future",
                 "system-name-in-use", "fixed-ids-in-use",
                 "data-file-missing"):
        n = len({c for c in want.refusals if c.code == code})
        if code in found and found[code][0] != n:
            yield "NUMBER of %s: %d, not %d" % (code, found[code][0], n)
    yield from check_skipped(want, said)
    if len(said) > 3000 or any(len(line) > 400 for line in said.splitlines()):
        yield "LONG: " + said
    if not want.refusals:
        yield "REFUSED: " + said
    if "damaged-graph" in codes:
        n = re.search(r"(\d+) problem", said)
        fsck = re.search(r"(\d+) problem", ge(src, "-e", "fsck")[2])
        if not n or fsck and n[1] != fsck[1]:
            yield "DAMAGE: %s, but fsck says %s" % (said, fsck)
        lost = [f for f in want.source.unreadable | set(want.source.copies)
                if ".json" in f and f.lstrip(".")[:12] not in
                want.source.nodes]
        if any(source.PLACEHOLDER.match(f) for f in lost) and \
                "brctl download" not in said:
            yield "NO ADVICE to download: " + said
        if any(source.COPY.match(f) for f in lost) and " may be " not in said:
            yield "NO ADVICE on a copy: " + said


def copied(a, b):
    """What can be copied of a graph. The rest is only left empty."""
    os.mkdir(b)
    for name in os.listdir(a):
        full = os.path.join(a, name)
        if source.FILE.match(name) and os.path.isfile(full):
            try:
                shutil.copyfile(full, os.path.join(b, name))
            except PermissionError:
                open(os.path.join(b, name), "w").close()
                os.chmod(os.path.join(b, name), 0)


def check_settled(spec, want, folder):
    """An import at a terminal, compared with a graph that is put right"""
    src = folder + "/s.g"
    answers = Answers(["keep", "leave out", "singly"][spec.style % 3],
                      spec.style)
    start = time.time() * 1000
    code, said = converse(folder, answers, "settled")
    if len(spec.nodes) > 10000:
        print("exit %d after %.0f s" % (code, time.time() - start / 1000),
              flush=True)
    yield from answers.problems
    if code:
        # Where nothing helps but another look, the check ends the input
        if want.source.damage and not answers.repaired and \
                "nothing was changed" in said:
            return
        yield "NOT SETTLED: exit %d: %s" % (code, said)
        return
    was = want.source
    if was.damage:
        copied(src, folder + "/fixed.g")
        ge(folder + "/fixed.g", "-e", "fix")
        was = source.Source(folder + "/fixed.g")
        was.copies = want.source.copies
        was.skipped = want.source.skipped
        # settle.py needs to know which data isn't there
        was.unreadable = want.source.unreadable
        if was.damage:
            yield "REPAIRED, but not by fix: %s" % was.damage
            return
    out = folder + "/settled"
    details = out + ".import.txt"
    if os.path.exists(details):
        with open(details) as f:
            said += f.read()
    known = rules.FIXED | was.nodes
    rebuilt = was.nodes - {n for n in want.source.nodes
                           if (n + ".json",) not in want.source.damage}
    lines = re.findall(r"^- (\d+) nodes? rebuilt.*\n((?:  .*\n)*)", said, re.M)
    if any(int(n) != len(rebuilt) for n, _ in lines) or rebuilt - set(
            re.findall(r"^  @(\w{12})", "".join(c for _, c in lines), re.M)):
        yield "REBUILT %s: %s" % (sorted(rebuilt), said)
    yield from check_named(said, [c for c in want.refusals
                                  if c.code == "data-file-missing"])
    made = settle.Made(out, known)
    found = ["PLACES: %s" % made.places] if len(made.places) > 1 else []

    def judged(way):
        now, unused = settle.settle(
            was, answers.keeps, (made.places or ["none"])[0], way)
        x = rules.Expected(now, True, settled=True)
        got = result.Result(out, known_ids(x))
        for n in made.ids():
            # It is made at some time of the import, beside the times that it
            # has from the day that it stands for
            known = [t for t in x.adds.get(n, ()) if t is not None]
            times = list(got.adds.get(n, collections.Counter())
                         - collections.Counter((t, 0) for t in known))
            if len(times) == 1 and times[0] and \
                    start - 1000 < times[0][0] < time.time() * 1000 + 1000:
                x.adds[n] = collections.Counter([*known, times[0][0]])
        wrong = result.compare(x, got) + ["MADE for nothing: " + t
                                          for t in unused]
        return len(wrong), wrong, x
    _, wrong, x = made.best(judged)
    if wrong:
        found.append("SETTLED %s: %d differences, such as %s" % (
            answers.plan, len(wrong), "; ".join(sorted(wrong)[:4])))
    yield from found or check_report(x, said)


def check_report(want, said):
    yield from check_named(said, want.said)
    rest = said + "\n"
    for files, words, most in zip(want.source.others(), (
            r"files? that fix kept, ", r"files? that ge doesn't know, "),
            (20, 3)):
        part = r"^- (\d+) %s.*\n((?:  .*\n|and .*\n)*)" % words
        for n, names in re.findall(part, rest, re.M) or [("0", "")]:
            shown = sum(rules.quoted(f)[1:-1][:50] in names and (
                not away or "not downloaded" in names) for f, away in files)
            if int(n) != len(files) or shown < min(len(files), most):
                yield "OTHER files %s: %s" % (files, said)
        rest = re.sub(part, "", rest, flags=re.M)
    # What a repair says of a node names all files with its id
    rest = re.sub(r"^  rebuild .*\n", "", rest, flags=re.M)
    yield from check_skipped(want, rest)
    # The cases are below their titles
    text = "\n".join(line for line in said.splitlines()
                     if line.startswith(("- ", "imported ")))
    for what, words in {
            "added": r"\bedges? added\b",
            "one with another": r"\blinks? became one\b",
            "left-out links": r"\blinks? left out\b",
            "empty dates": r"\bnodes? left out, of the tree of dates\b",
            "left-out times": r"\btimes? left out that\b"}.items():
        numbers = {int(line.split()[1]) for line in text.splitlines()
                   if re.search(words, line)} or {0}
        if want.counts[what] not in numbers:
            yield "COUNT %s: %s, not %s: %s" % (
                what, want.counts[what], numbers, text)
    n = re.search(r"imported (\d+) nodes?, (\d+) edges? and (\d+) data", text)
    if not n or tuple(map(int, n.groups())) != want.numbers:
        yield "COUNT all: %s: %s" % (want.numbers, said)


def listings(path, ids):
    code, out, err = ge(path, "-e", "\n".join(
        "cd @%s\nnid\nls" % n for n in ids))
    text = re.sub(r"\n {4}", " ", COLOUR.sub("", out.decode()))
    # A label or tag that is too long for a line is followed by a line end
    parts = re.split(r"^@(\w{12})\n", text, flags=re.M)[1:]
    if code or parts[::2] != ids:
        raise ValueError("ls: %s %s" % (code, err))
    for n, part in zip(ids, parts[1::2]):
        part = part.removesuffix("\n").removesuffix("no targets")
        at = 0
        while at < len(part.rstrip()):
            m = ENTRY.match(part, at)
            if not m:
                raise ValueError("a line of ls: " + part[at:at + 200])
            yield n, m[1], m[2], frozenset(
                rules.nfc(t).strip('"') for t in re.findall(
                    r'#(%s|[^\s,"]+)' % STRING, m[3])), m[4]
            at = m.end()


def check_reading(want, got, folder, said):
    """What ge lists at every node, in both graphs. A node has the tags that
    it had, and maybe more, and stays in the lists that it was in."""
    src = want.source
    # Opening the graph adds the system nodes that it lacks, and with them
    # edges that an import has to carry over
    copy = shutil.copytree(folder + "/s.g", folder + "/full.g",
                           symlinks=True)
    ge(copy, "-e", "nid")
    full = source.Source(copy)
    old = list(listings(copy, sorted(full.nodes)))
    new = list(listings(folder + "/out", sorted(
        got.id_of.get(n, n) for n in want.nodes)))

    def compare(which, edges, entries):
        a = collections.Counter(edges)
        b = collections.Counter(e[:3] for e in entries)
        for e in (a - b) + (b - a):
            yield "LISTED in the %s graph: %s %r" % (
                which, "not" if e in a else "wrongly", e)
    yield from compare("old", ((s, rules.shown(t), o)
                               for s, t, o in full.edges), old)
    label = {rules.MEMBER: ".", rules.KIND_OF: "kind-of"}
    for text, n in rules.SYSTEM_LABELS.items():
        label[n] = text
    listed = {(s, o) for s, l, o in want.edges if l == rules.MEMBER}
    lists = {o for _, t, o in src.edges if t in rules.LISTS}
    for s, t, o in src.edges:
        if s in lists - {rules.URLS, rules.TAGS} - want.left_out and (
                # (of what stays but is left out as a date, the end says it)
                o in want.nodes - want.left_out
                and t not in rules.SYSTEM_LABELS
                and (s, o) not in listed):
            yield "LIST @%s lost @%s" % (s, o)
    yield from compare("new", ((
        got.id_of.get(s, s), label.get(l) or rules.shown(
            want.data[l].decode()), got.id_of.get(o, o))
        for s, l, o in want.edges), new)
    shows = {e[2]: e[3:] for e in new}
    tagged = {}
    for s, l, o in want.edges:
        if s == rules.TAGS:
            for a, b, c in want.edges:
                if (a, b) == (o, rules.MEMBER):
                    tagged.setdefault(c, set()).add(label.get(
                        l) or rules.nfc(rules.shown(
                            want.data[l].decode())).strip('"'))
    for _, _, o, tags, date in old:
        if o not in shows:
            continue
        for tag in tags - shows[o][0]:
            if not tag and "(tags-without-name)" in said:
                continue
            # How the nodes of this tag lead here
            named = {s for tags, l, s in src.edges if tags == rules.TAGS
                     and rules.nfc(rules.shown(l)).strip('"') == tag}
            ways = {(s, t) for s, t, b in src.edges
                    if s in named - want.left_out and b == o}
            if not all(s in (rules.URLS, rules.TAGS, rules.SEQUENCE)
                       or t in rules.SYSTEM_LABELS for s, t in ways):
                yield "TAG lost at @%s: %s" % (o, tag)
        # A type that is a tag too tags the files that the import gives it
        if shows[o][0] != tagged.get(o, set()):
            yield "TAGS of @%s: %s" % (o, shows[o][0])
        # Node files show no year before 1000
        if o not in want.future and date != shows[o][1] and (
                date or not shows[o][1].startswith("0")):
            yield "DATE of @%s: %s, was %s" % (o, shows[o][1], date)


def view(want):
    return want.nodes, want.edges, want.data, want.adds


def known_ids(want):
    return rules.FIXED | want.source.nodes - want.gone


def check_checker(spec, want, got, folder):
    """Whether differences made by hand are noticed"""
    r = random.Random(spec.style)
    others = []
    for kind, x in r.sample(spec.pieces(), min(6, len(spec.pieces()))):
        others.append(spec.without([(kind, x)]))
        if kind == "edges":
            s, t, o = x
            for e in (o, t, s), (s, t + "x", o):
                others.append(spec.without([(kind, x)]))
                others[-1].edge(*e)
    for n in list(spec.data)[:3]:
        others.append(spec.without([]))
        others[-1].data[n] += b"\0"
    for other in others:
        with tempfile.TemporaryDirectory(dir=folder) as f:
            other.write(f + "/s.g")
            changed = rules.Expected(source.Source(f + "/s.g"), True)
        if not changed.refusals and view(changed) != view(want) and \
                not result.compare(changed, got):
            yield "PLANTED and missed: a changed source"
    blobs = [os.path.join(a, x) for a, _, xs in os.walk(
        folder + "/out/blobs") for x in xs][:1]
    for change in TAMPER + blobs:
        shutil.copytree(folder + "/out", folder + "/copy")
        if change in blobs:
            with open(change.replace("/out/", "/copy/"), "ab") as f:
                f.write(b"x")
        else:
            db = sqlite3.connect(folder + "/copy/graph.sqlite3")
            db.execute(change)
            db.commit()
            db.close()
        if not result.compare(want, result.Result(
                folder + "/copy", known_ids(want))):
            yield "PLANTED and missed: " + change
        shutil.rmtree(folder + "/copy")


def judge(spec, folder, more=False):
    """The kind of run, the differences and the message"""
    src = folder + "/s.g"
    spec.write(src)
    try:
        before = source.snapshot(src)
        want = rules.Expected(source.Source(src), spec.style % 2)
        cut = ["--cut-future-times"] if want.cut and want.future else []
        code, _, said = run_import(folder, *cut)
        kind = "refused" if code else "imported"
        found = []
        if source.snapshot(src) != before:
            found.append("SOURCE changed")
        beside = set(os.listdir(folder)) - {"s.g", *(
            () if code else ("out", "out.import.txt"))}
        if os.path.exists(folder + "/out.import.txt"):
            with open(folder + "/out.import.txt") as f:
                said += f.read()
        if beside:
            found.append("LEFT beside the target: %s" % beside)
        if code:
            found += check_refusal(want, said, src)
            found += check_settled(spec, want, folder)
            if source.snapshot(src) != before:
                found.append("SOURCE changed by the questions")
        elif want.refusals:
            found += ["NOT REFUSED %s: %s" % (c, said) for c in sorted(
                {c.code for c in want.refusals})]
        else:
            got = result.Result(folder + "/out", known_ids(want))
            found += (wrong := result.compare(want, got))
            found += check_report(want, said)
            if more and not wrong:
                found += check_reading(want, got, folder, said)
                found += check_checker(spec, want, got, folder)
                run_import(folder, *cut, name="two")
                two = result.Result(folder + "/two", known_ids(want))
                found += ["TWICE: " + f for f in result.compare(want, two)]
        return kind, found, said
    finally:
        for what, name in spec.odd:
            if what == "unreadable" and os.path.exists(src + "/" + name):
                os.chmod(src + "/" + name, 0o600)


def run(seed):
    spec = generate.generate(seed)
    with tempfile.TemporaryDirectory() as folder:
        try:
            return seed, *judge(spec, folder, seed % 3 == 0)
        except Exception as e:
            return seed, "failed", ["FAILED %s: %s" % (
                type(e).__name__, str(e)[:500])], ""


def reduce(seed, wanted):
    def bad(spec):
        with tempfile.TemporaryDirectory() as folder:
            try:
                _, found, said = judge(spec, folder, seed % 3 == 0)
            except Exception as e:
                found, said = ["FAILED %s" % type(e).__name__], str(e)
        hits = [f for f in found if wanted in f]
        return hits and (hits, said)
    spec = generate.generate(seed)
    last = bad(spec)
    if not last:
        sys.exit("no such difference")
    size = len(spec.pieces())
    while size:
        i, shrunk = 0, False
        while i < len(spec.pieces()):
            less = spec.without(spec.pieces()[i:i + size])
            if len(less.pieces()) < len(spec.pieces()) and (now := bad(less)):
                spec, last, shrunk = less, now, True
            else:
                i += size
        size = size // 2 if size > 1 else int(shrunk)
    for name, value in vars(spec).items():
        if value:
            print("%s: %r" % (name, value))
    print("\n".join(last[0]) + "\n\n" + last[1])


def check_seeds(first, count, workers=3):
    kinds, signs = collections.Counter(), {}
    with multiprocessing.Pool(workers) as pool:
        for seed, kind, found, _ in pool.imap_unordered(
                run, range(first, first + count), 4):
            kinds[kind] += 1
            for f in found:
                signs.setdefault(re.split(":| @", f)[0], []).append(
                    (len(f), seed, f))
    print("%d graphs: %s" % (count, dict(kinds)))
    for sign, cases in sorted(signs.items(), key=lambda x: -len(x[1])):
        print("%5d in %d graphs, e.g. seed %d: %s" % (
            len(cases), len({c[1] for c in cases}), *min(cases)[1:]))
    return len(signs)


def check_types():
    """The type model against the vectors that every program shares"""
    path = rules.ROOT_DIR / "docs/storage-sync-vectors/types.json"
    bad = 0
    for c in json.loads(path.read_text())["cases"]:
        got = rules.Types().find(
            c["file"], bytes.fromhex(c["hex"]),
            [c["name"]] if "name" in c else [])
        if got != c["type"]:
            bad += 1
            print("TYPE of the model: %s: %s, not %s" % (
                c["note"], got, c["type"]))
    return bad


def check_cases():
    """Each case prepares a folder. The import then has to refuse with the
    code, or to succeed if there is none."""
    bad = 0
    file = shutil.which("file")
    n = "AAAAAAAAAAA1"

    def case(name, code, prepare=None, target="out", script=None, left=""):
        nonlocal bad
        with tempfile.TemporaryDirectory() as folder:
            folder = os.path.realpath(folder)
            spec = generate.Spec()
            spec.edge(rules.ORIGIN, "a", n)
            spec.data[n] = b"hello"
            spec.write(folder + "/s.g")
            if prepare:
                prepare(folder)
            path = ""
            if script:      # stands for file(1), and so runs in the middle
                path = folder + "/bin:"
                os.mkdir(folder + "/bin")
                with open(folder + "/bin/file", "w") as f:
                    f.write("#!/bin/sh\ncd '%s'\n%s\nexec %s \"$@\"\n" % (
                        folder, script, file))
                os.chmod(folder + "/bin/file", 0o755)
            before = set(os.listdir(folder))
            exit_, _, said = run_import(folder, name=target, path=path)
            new = set(os.listdir(folder)) - before
        problems = []
        if (exit_ == 0) != (code == ""):
            problems.append("exit %s" % exit_)
        if code not in ("", "stopped") and "(%s)" % code not in said:
            problems.append("not " + code)
        if new != (set() if code else {"out"}):
            problems.append("new: %s" % new)
        if left not in said:
            problems.append("doesn't name " + left)
        bad += bool(problems)
        print("%-38s %s" % (name, "\n    ".join([
            "; ".join(problems), *said.splitlines()]) if problems else "ok"))

    case("an ordinary import", "")
    case("an empty directory at the target", "target-exists",
         lambda f: os.mkdir(f + "/out"))
    case("a file at the target", "target-exists",
         lambda f: open(f + "/out", "w").close())
    case("a broken link at the target", "target-exists",
         lambda f: os.symlink("nowhere", f + "/out"))
    case("no parent directory", "no-parent-directory", target="no/out")
    case("a target in the source", "target-inside-source", target="s.g/out")
    case("a target in the source, by a link", "target-inside-source",
         lambda f: os.symlink("s.g", f + "/link"), target="link/out")
    case("no source", "no-graph-directory",
         lambda f: os.rename(f + "/s.g", f + "/other"))
    case("what a killed import left", "",
         lambda f: os.mkdir(f + "/.out.importing1"), left=".out.importing1")
    for name, script in {
            "a data file changes": "echo x >> s.g/%s.data" % n,
            "another file of the same size and date":
                "cp -p s.g/%s.data x; mv x s.g/%s.data" % (n, n),
            "a data file is added": "echo x > s.g/%s.data" % rules.ORIGIN,
            "a file is removed": "rm -f s.g/%s.json" % n}.items():
        case(name, "source-changed", script=script)
    case("an unknown file is added", "", script="echo x > s.g/new")
    case("no type found", "no-file-type", script="exit 1")
    case("interrupted", "stopped", script="kill -INT $PPID; sleep 1")
    case("terminated", "stopped", script="kill -TERM $PPID; sleep 1")
    return bad


def check_big(size=50000):
    with tempfile.TemporaryDirectory() as folder:
        spec = generate.generate(1, size)
        for i, n in enumerate(sorted(spec.data)[::200]):
            spec.data[n] = random.Random(i).randbytes(8 << 20)
        spec.write(folder + "/s.g")
        print("%d nodes, %d edges, %d data files" % (
            len(spec.nodes), len(spec.edges), len(spec.data)), flush=True)
        spec.style = 0      # keeps what the new graph has no place for
        found = list(check_settled(spec, rules.Expected(
            source.Source(folder + "/s.g"), True), folder))
        print("%d differences" % len(found), *(
            f[:2000] for f in found[:10]), sep="\n")
        return len(found)


def main(args):
    if args[:1] == ["--ge"]:
        os.environ["GE"] = args[1]
        args = args[2:]
    if not args or not os.environ.get("GE"):
        sys.exit(__doc__ + "\nGE holds the path of ge if --ge isn't given.")
    os.environ["GE"] = os.path.abspath(os.environ["GE"])
    # ge keeps the history of its commands there, and not the user's
    with tempfile.TemporaryDirectory() as folder:
        os.environ["CHECK_HISTORY"] = folder
        if args[0] == "reduce":
            return reduce(int(args[1]), " ".join(args[2:]))
        if args[0] == "cases":
            return check_cases()
        if args[0] == "big":
            return check_big(*map(int, args[1:]))
        return check_types() + check_seeds(*map(int, args))


if __name__ == "__main__":
    sys.exit(1 if main(sys.argv[1:]) else 0)
