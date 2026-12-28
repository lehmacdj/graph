#!/usr/bin/env python3
"""Imports graphs of node files with ge, and compares with the rules.

check.py [--ge PATH] FIRST COUNT [WORKERS]   random graphs, by their seeds
check.py [--ge PATH] reduce SEED [TEXT]      a small graph with a difference
check.py [--ge PATH] cases                   targets, changes, interruptions
check.py [--ge PATH] big [NODES]             a large graph, with time taken
"""
import collections
import itertools
import json
import multiprocessing
import os
import random
import re
import shlex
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


def ge(*args, path="", **options):
    """The exit code, the output and the messages"""
    env = {**os.environ, "XDG_DATA_HOME": os.environ["CHECK_HISTORY"],
           "TERM": "dumb", "PATH": path + os.environ["PATH"]}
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


def in_full(said):
    """The lines of a refusal, without the commands. What is listed below a
    node that is left out gets that node, with its date."""
    lines, node = [], None
    for line in said.splitlines():
        if m := re.match(r"(?:[a-z]+-[a-z]+|the (?:year|month|day|dates) .*), "
                         r"(@\w{12}):\Z", line):
            node = m[1]
            about = " " + line
        elif not line:
            node = None
        elif node and (m := re.match(r"- (%s) (to|from) (@.*)" % STRING,
                                     line)):
            for other in re.findall(r"@\w{12}", m[3]):
                ends = (node, other) if m[2] == "to" else (other, node)
                dates = "".join(re.findall(r" \([^)]*\)", m[3]))
                lines.append("- %s %s %s%s%s" % (
                    ends[0], m[1], ends[1], dates, about))
        elif node and line.startswith("- "):
            lines.append("- " + node + line[1:] + about)
        elif not line.startswith(("  ", "to take the date from it")):
            lines.append(line)
    return "\n".join(lines)


def check_named(said, must, may):
    """Both ways: each case is on a line, and each line is of a case"""
    lines = said.splitlines()
    for case in must:
        if not any(rules.names(case, line) for line in lines):
            yield "NOT NAMED %s: %r" % (case.code, case.parts)
    text = repr([c.parts for c in [*must, *may]])
    for line in lines:
        ids = re.findall(r"@(\w{12})\b|(?<![\w.])(\w{12})\.(?:data|json)\b",
                         line)
        # A field of an edge is named with the edge
        if " has the field " not in line and any(
                a + b not in text for a, b in ids) or re.match(
                r"\s*- ", line) and not any(
                rules.names(c, line) for c in [*must, *may]):
            yield "NAMED WRONGLY: " + line


def check_skipped(want, said):
    damage = {d[0] for d in want.source.damage}
    for f in want.source.skipped - damage:
        if any(re.search(r"(?<!\w)%s(?!\w)" % re.escape(name), said)
               for name in (f, rules.quoted(f)[1:-1])):
            yield "NAMED a file to skip: %r: %s" % (f, said)


def check_refusal(want, said, src):
    codes = set(re.findall(r"\(([a-z]+(?:-[a-z]+)+)\)", said))
    must = [c for c in want.refusals if c.code in codes]
    for code in {c.code for c in want.refusals if c not in must}:
        yield "NOT REFUSED %s: only %s" % (code, sorted(codes))
    for code in codes - {c.code for c in want.refusals + want.beside}:
        yield "REFUSED WRONGLY %s: %s" % (code, said)
    yield from check_named(in_full(said), must, want.beside)
    for m in re.finditer(
            r"^to take the date from it(.*):\n(?:  `?rm .*/@(\w{12})`?\n?)+",
            said, re.M):
        ids = set(re.findall(r"@(\w{12}) \(", m[1]))
        if ids != want.losing(m[2]):
            yield "LOSE A TIME by %s: %s, not %s" % (
                m[2], ids, want.losing(m[2]))
    yield from check_skipped(want, said)
    if "download" not in said and any(
            source.PLACEHOLDER.match(f) and (
                "unreadable-files" in codes or ".json" in f and
                f[1:13] not in want.source.nodes)
            for f in want.source.unreadable):
        yield "NO ADVICE to download: " + said
    if "times-in-the-future" in codes and not (
            "--cut-future-times" in said and
            time.strftime("%Y-%m-%d") in said):
        yield "NO ADVICE on the clock: " + said
    first = min(map(said.find, codes), default=0)
    if "damaged-graph" not in codes and not re.search(
            r"make another first(.|\n)*keep the original", said[:first]):
        yield "NO ADVICE on a copy: " + said
    if not want.refusals and codes <= {"data-without-node"}:
        yield "REFUSED: " + said
    if "damaged-graph" in codes:
        n = re.search(r"(\d+) problem", said)
        fsck = re.search(r"(\d+) problem", ge(src, "-e", "fsck")[2])
        if not (n and "fsck" in said and "fix" in said) or \
                fsck and n[1] != fsck[1]:
            yield "DAMAGE: %s, but fsck says %s" % (said, fsck)


IN_GE = {"nodes-left-out-in-use", "system-name-in-use", "label-with-nul",
         "system-node-data", "fixed-ids-in-use"}


def commands(said, choice):
    """Those that a refusal gives, in their order: whether it's for a shell,
    and the command. Where a node's edges can be moved or removed, it's the
    one that is chosen."""
    todo, use = [], True
    for line in said.splitlines():
        shell = typed(line.partition("in a shell: ")[2])
        if line.startswith("No step here deletes a file"):
            todo.append((True, shell))
        elif not line.startswith("  "):
            use = not re.match("to (move|remove) ", line) or \
                line.startswith("to %s " % choice)
            # Only this can be done with the edges of an index
            use |= "has no node here to lead to" in line
        elif use and line.startswith("  in a shell: "):
            todo.append((True, shell))
        elif use:
            todo.append((False, typed(line)))
    return todo


def typed(line):
    """A printed command, without the backticks around it"""
    return re.sub(r"\A`(.*)`\Z", r"\1", line.strip())


def in_shell(command, folder):
    """Only on the files of this test, whatever ge printed"""
    words = shlex.split(command)
    if any(w.startswith("/") and not os.path.realpath(w).startswith(
            os.path.realpath(folder) + "/") for w in words) or \
            "rm" in words or "~" in command:
        raise ValueError("a command for elsewhere: " + command)
    subprocess.run(["/bin/sh", "-c", command], check=True, cwd=folder)


def edges_held(want, src):
    """How often each label leads from somewhere to a node that is imported,
    or to one that the commands made. A label that was in use gets a
    number, and a date is taken from a system node on purpose."""
    old, found = want.source.nodes, collections.Counter()
    for e in src.edges:
        s, t, o = e
        if s == rules.ROOT or o in rules.OF_NODE_FILES and (
                e in want.chain_edges):
            continue
        if o not in old or o in rules.NOT_IN_NODE_FILES or (
                o in want.days and o in want.gone and e in want.moved):
            o = "a new node"
        elif o in want.gone:
            continue        # as is one into an index, which is only removed
        found[re.sub(r"( \(\d+\))+\Z", "", t.replace("\0", "")), o] += 1
    return found


def data_held(src, aside):
    found = collections.Counter(src.data.values())
    for name in os.listdir(aside) if os.path.isdir(aside) else ():
        if ".data" in name:
            with open(os.path.join(aside, name), "rb") as f:
                found[f.read()] += 1
    return found


def check_commands(want, said, src, choice):
    """Whether the import goes through once the commands were typed"""
    for tries in range(1, 5):
        todo = commands(said, choice)
        if any(line.startswith("(") for _, line in todo):
            return
        for shell, lines in itertools.groupby(todo, lambda x: x[0]):
            lines = [line for _, line in lines]
            if shell:
                for line in lines:
                    in_shell(line, os.path.dirname(src))
                continue
            # In one run, as a user would type them
            code, _, err = ge(src, "-e", "\n".join(lines))
            if code:
                yield "COMMANDS to %s fail: %s: %s" % (choice, err, lines)
                return
        now = rules.Expected(source.Source(src), want.cut)
        cut = ["--cut-future-times"] if want.cut else []
        code, _, said = run_import(os.path.dirname(src), *cut, name="after")
        if bool(code) != bool(now.refusals):
            yield "COMMANDS to %s: refused %s, but %s: %s" % (
                choice, bool(code), now.refusals, said)
            return
        if not code:
            # ge adds edges to a system node that it opens. If that node is a
            # date without other uses, they are its first ones.
            if tries > 1 and not (
                    set(want.days) & rules.OF_NODE_FILES - want.as_date):
                yield "COMMANDS to %s: it took %d rounds" % (choice, tries)
            move = choice == "move"
            lost = data_held(want.source, "") - data_held(
                now.source, "" if move else src + ".moved-aside")
            if move:
                lost += edges_held(want, want.source) - edges_held(
                    want, now.source)
            if lost:
                yield "COMMANDS to %s lost %s" % (choice, list(lost)[:3])
            return
    yield "COMMANDS to %s don't end: %s" % (choice, said)


def check_report(want, said):
    yield from check_named(said, want.said, [])
    yield from check_skipped(want, said)
    summary = re.search(r"imported \d+ node", said)
    for case in want.warned:
        if summary and any(rules.names(case, line) for line in
                           said[:summary.start()].splitlines()):
            yield "WARNED before the summary: %r: %s" % (case.parts, said)
    # Labels can hold any words, so the counts are looked for without them
    text = re.sub(STRING, "", said)
    for what, words in {
            "added": r"\b(added|adds)\b.*(link|edge)|(link|edge).*\badded\b",
            "one with another": r"(link|edge).*\b(one|same|merged)\b",
            "left-out links": r"(link|edge).*(system-nodes|sequence-ids)",
            "empty dates": r"left out.*node.*(date|day)",
            "left-out times": r"left out.*\btimes? that"}.items():
        lines = [s for s in re.split(r"[\n;]|\. |(?:,| and) (?=\d)", text)
                 if re.search(words, s) and not s.startswith("- ")
                 and (what == "left-out links") == ("sequence-ids" in s)]
        numbers = {int(n.replace(",", "")) for s in lines
                   for n in re.findall(r"\b\d[\d,]*\b", s)} or {0}
        if want.counts[what] not in numbers:
            yield "COUNT %s: %s, not %s: %s" % (
                what, want.counts[what], numbers, lines)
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
                o in want.nodes and t not in rules.SYSTEM_LABELS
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
        beside = set(os.listdir(folder)) - {"s.g", "" if code else "out"}
        if beside:
            found.append("LEFT beside the target: %s" % beside)
        if code:
            found += check_refusal(want, said, src)
            if want.refusals and not want.source.bad_data and {
                    c.code for c in want.refusals} <= IN_GE:
                found += check_commands(
                    want, said, src, ["move", "remove"][spec.style // 2 % 2])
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
            "a file is added": "echo x > s.g/new",
            "a data file is added": "echo x > s.g/%s.data" % rules.ORIGIN,
            "a file is removed": "rm -f s.g/%s.json" % n}.items():
        case(name, "source-changed", script=script)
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
        want = rules.Expected(source.Source(folder + "/s.g"), True)
        start = time.time()
        code, _, said = run_import(
            folder, *["--cut-future-times"][:len(want.future)])
        print("exit %d after %.0f s" % (code, time.time() - start))
        if code or want.refusals:
            print(said[:2000], want.refusals[:5])
            return 1
        got = result.Result(folder + "/out", known_ids(want))
        found = result.compare(want, got)
        print("%d differences" % len(found), *found[:10], sep="\n")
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
