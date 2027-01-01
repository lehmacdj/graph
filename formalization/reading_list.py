#!/usr/bin/env python3
"""The rules of the specification with the tests that check them, to read.

    python3 formalization/reading_list.py    checks that it can be made
    python3 formalization/reading_list.py --write <directory>
        writes it there as HTML pages, and removes all others there

scripts/merge.sh does both, and writes it to local/reading-list/ in the default
workspace. The pages name tests by file and line without a link, since GitHub
doesn't have the commit before a push.

What this can't read or place is an error, so that no test is left out in
silence. It takes for granted that check_rules.py passes.
"""

import json
import pathlib
import re
import subprocess
import sys
from collections import defaultdict, namedtuple
from functools import cache
from html import escape

import check_rules
from check_rules import (CHAPTERS, GE_DOCS, HASKELL_STRING, HERE, LOADED, ROOT,
                         VECTORS, anchor, plain)

SPEC = ROOT / "docs/storage-sync-next.md"
# They say what is left to do and to decide, and state no rules.
WITHOUT_RULES = {"implementation-plan", "open-questions"}
UNNAMED = "tests-that-no-rule-names"

# name is what a rule calls it, title what a reader sees, and within the names
# of what is around it. Without a name, it is a whole file, or tests that get
# their names while they run. A rule can call those by any other text in the
# lines of their group, which are the span.
Test = namedtuple("Test", "group name title line within span",
                  defaults=((), (0, 0)))

errors = []


def error(path, line, what):
    errors.append("%s:%d: error: %s" % (path.relative_to(ROOT), line, what))


# ---- reading tests

def words(name):
    """The words of a name in camel case, or with _ or -"""
    if "-" in name or "_" in name:
        return re.sub("[_-]+", " ", name).strip()
    parts = re.findall(r"[A-Z]+s?(?![a-z])\d*|[A-Z]?[a-z\d]+", name)
    return " ".join(w if re.match(r"[A-Z][A-Z\d]", w) else w.lower()
                    for w in parts)


def line_at(text, position):
    return text.count("\n", 0, position) + 1


def after_brackets(text, start):
    """Where the brackets end that begin at start, or None"""
    depth = 0
    string_or_bracket = re.compile(r'"(?:[^"\\]|\\.)*"|[()]', re.S)
    for match in string_or_bracket.finditer(text, start):
        depth += {"(": 1, ")": -1}.get(match[0], 0)
        if depth == 0:
            return match.end()


def haskell_tests(path, text):
    text = check_rules.without_quotes(text)
    # as tasty-discover finds them
    groups, group, around, found = {}, None, [], []
    for match in re.finditer(
            r"^((?:prop|scprop|hprop|unit|spec|test|tasty)_[\w']*)(\s*(?:::|=))?"
            r"|\b(it|prop|specify|describe|context|goldenTest\w*"
            r"|test(?:Case|Group|Property))\s+(?=[\"(])"
            r"|--.*|" + HASKELL_STRING, text, re.M):
        if match[1]:
            line = line_at(text, match.start())
            if match[1] not in groups and not match[2]:
                error(path, line, "can't read how this test begins")
            group, around = match[1], []
            groups.setdefault(group, line)
        elif match[3]:
            start = match.end()
            end = after_brackets(text, start) if text[start] == "(" else \
                re.compile(HASKELL_STRING).match(text, start).end()
            if end is None:
                error(path, line_at(text, start), "can't read this test's name")
                continue
            called = text[start:end]
            literal = [re.sub(r"\\\s+\\", "", s)
                       for s in re.findall(HASKELL_STRING, called)]
            column = match.start() - text.rfind("\n", 0, match.start())
            while around and around[-1][0] >= column:
                around.pop()
            is_group = match[3] in ("describe", "context", "testGroup")
            if not literal or not re.match(r'"|.*(<>|\+\+)', called, re.S):
                if not is_group:
                    found.append(Test(group, None, "named only while it runs",
                                      line_at(text, start),
                                      tuple(name for _, name in around)))
                continue
            # What isn't literal in the name becomes a "…".
            title = re.sub(r"\\\s+\\", "", called)
            if title[0] == "(":
                pieces = re.split(HASKELL_STRING, title[1:-1])
                title = "".join(p if i % 2 else "…" if re.search(r"\w", p)
                                else "" for i, p in enumerate(pieces))
            else:
                title = title[1:-1]
            title = re.sub(r"\\([\"\\])", r"\1", title)
            if is_group:
                around.append((column, literal[0]))
            else:
                found.append(Test(group, literal[0], title,
                                  line_at(text, start),
                                  tuple(name for _, name in around)))
    ends = [*list(groups.values())[1:], line_at(text, len(text)) + 1]
    spans = {name: (line, end)
             for (name, line), end in zip(groups.items(), ends)}
    found = [test if test.name or not test.group else
             test._replace(span=spans[test.group]) for test in found]
    for name, span in spans.items():
        if not any(test.group == name for test in found):
            found.append(Test(name, None, words(name.partition("_")[2]),
                              span[0], span=span))
    return sorted(found, key=lambda test: test.line)


def swift_tests(path, text):
    found = []
    suites = [(m.start(), m[1]) for m in re.finditer(
        r"^(?:[@\w].*?)?\b(?:struct|class|actor|enum|extension) (\w+)", text,
        re.M)]
    beginning = r"^(?!\s*//).*?@Test\b"
    if "XCTestCase" in text:
        beginning += r"|^[^/\n]*(?=\bfunc test)"
    for match in re.finditer(beginning, text, re.M):
        line, end = line_at(text, match.start()), match.end()
        if text[end:end + 1] == "(" and "@Test" in match[0]:
            end = after_brackets(text, end) or end
        name = re.compile(r"(?:\s|@\w+(?:\([^()]*\))?|\b(?!func\b)\w+\b)*"
                          r"\bfunc (\w+)").match(text, end)
        if not name:
            error(path, line, "can't read how this test begins")
            continue
        suite = [s for start, s in suites if start < match.start()]
        found.append(Test(suite[-1] if suite else None, name[1],
                          words(name[1]), line_at(text, name.start(1))))
    return found


def simple_tests(pattern, prefix=""):
    """For languages in which a test begins with its name. The pattern's first
    group is the name, and what it finds without a name can't be read."""
    def read(path, text):
        found = []
        for match in re.finditer(pattern, text, re.M):
            line = line_at(text, match.end())
            if match[1]:
                found.append(Test(None, match[1],
                                  words(match[1].removeprefix(prefix)), line))
            else:
                error(path, line, "can't read how this test begins")
        return found
    return read


def whole(path, text):
    return [Test(None, None, words(path.stem) if path.suffix == ".golden"
                 else path.name, 1)]


READERS = {
    ".hs": haskell_tests,
    ".swift": swift_tests,
    ".py": simple_tests(r"^ *(?:async )?def (?=test)(\w+(?=\())?", "test_"),
    ".lean": simple_tests(r"^(?:@\[.*\] *|private |protected )*"
                          r"(?:theorem|lemma)\b(?: (\w\S*))?"),
    ".hcl": simple_tests(r"^ *run\b(?: \"(\w+)\")?"),
    ".tla": whole,
    ".golden": whole,
}


@cache
def read_tests(path):
    text = path.read_text(errors="replace")
    found = READERS[path.suffix](path, text) if path.suffix in READERS else []
    # A program in a place for tests, or called a test, is one as a whole.
    is_program = text.startswith("#!") or path.suffix in (".js", ".mjs", ".ts")
    if not found and is_program and re.search(
            r"(?:^|[/_.-])tests?(?:$|[/_.-])", str(path.relative_to(ROOT))):
        return whole(path, text)
    return found


def comment(path, text, line):
    """What stands right above a line, or for Python below it"""
    lines = text.split("\n")
    if path.suffix == ".py":
        found = re.compile(r'def [^"]*?:\n\s*"""(.*?)(?:"""|\n\n)', re.S) \
            .match("\n".join(lines[line - 1:]).lstrip())
        return plain(found[1]) if found else ""
    if path.suffix == ".json":
        found = re.match(r' *"note": *(".*")', "".join(lines[line:line + 1]))
        return json.loads(found[1]) if found else ""
    if path.suffix == ".lean":
        above = "\n".join(lines[:line - 1])
        found = re.search(r"/--((?:(?!-/).)*)-/\s*\Z", above, re.S)
        return plain(found[1]).replace("**", "") if found else ""
    mark = {".swift": "//", ".hs": "--", ".hcl": "#"}.get(path.suffix)
    if not mark:
        return ""
    start = line - 1
    while start and lines[start - 1].lstrip().startswith("@"):
        start -= 1  # attributes in lines of their own
    end = start
    while start and lines[start - 1].lstrip().startswith(mark):
        start -= 1
    return plain(" ".join(re.sub(r"^\s*(///?|-- \||--|#)", "", one)
                          for one in lines[start:end]))


# ---- writing HTML

HEAD = """<!doctype html>
<html lang="en">
<meta charset="utf-8">
<meta name="viewport" content="width=device-width, initial-scale=1">
<style>
:root { color-scheme: light dark; --muted: light-dark(#666, #a5a5a5) }
body { font: 16px/1.5 system-ui; max-width: 46rem; margin: 2rem auto;
  padding: 0 1rem; overflow-wrap: anywhere;
  background: light-dark(#fff, #1b1b1a); color: light-dark(#1c1c1a, #e8e8e6) }
a { color: light-dark(#0b5cad, #7db8f5) }
h1, h2, h3, h4 { line-height: 1.25; margin: 2rem 0 .5rem }
p { margin: 1.2rem 0 .3rem }
ul { margin: .3rem 0; padding-left: 1.2rem }
small { color: var(--muted) }
summary { cursor: pointer; margin: .5rem 0 }
code { font: .9em ui-monospace, Menlo, monospace }
table { border-collapse: collapse }
th, td { padding: .3rem .6rem; border-bottom: 1px solid var(--muted);
  text-align: left }
th + th, td + td { text-align: right }
</style>
"""


def shown(text):
    """Text as HTML, with what is between backticks as code"""
    return re.sub("`([^`]+)`", r"<code>\1</code>", escape(text, quote=False))


def page(title, lines):
    return "%s<title>%s</title>\n<h1>%s</h1>\n%s\n" % (
        HEAD, escape(title.replace("`", "")), shown(title), "\n".join(lines))


def code(text):
    return "<b><code>%s</code></b>" % escape(text, quote=False)


END = re.compile(r"(?<!e\.g)(?<!i\.e)[.!?][)\"”*`]*(?= |$)"
                 r"|(?:^| )(?:-|\d+\.)(?= )|\||`{3}")


def sentence(rule, section, told):
    """The rule's words in bold, in the sentence of the chapter that has them.
    If the page has told the sentence, its other words are left out."""
    at = section.find(rule)
    if section.count("```", 0, at) % 2:
        return code(rule)
    ends = [m for m in END.finditer(section)
            if m[0] == "```" or not section.count("`", 0, m.start()) % 2]
    start = max((m.end() for m in ends if m.end() <= at), default=0)
    # A rule that ends with its sentence needs nothing after it.
    after = next((m for m in ends if m.start() >= at + len(rule) - 1), None)
    end = len(section) if not after else after.end() \
        if section[after.start()] in ".!?" else after.start()
    before, words, after = section[start:at], rule, section[at + len(rule):end]
    # Code that the rule begins or ends in is shown whole.
    if before.count("`") % 2:
        before, _, rest = before.rpartition("`")
        words = "`" + rest + words
    if words.count("`") % 2:
        rest, _, after = after.partition("`")
        words += rest + "`"

    def simple(text):
        text = re.sub(r"\[([^]]*)\]\([^)]*\)", r"\1", text)
        text = re.sub(r"\[(OPEN|AGENT CHOICE):[^]]*\]|\(permanent\)", "", text)
        text = re.sub(r" +(?=[.,;:])", "", text.replace("**", ""))
        # Cells of a table, but not code
        text = re.sub(r"(`[^`]*`)|(?<!\\)\|", lambda m: m[1] or "·", text)
        return re.sub(r"\\([|*_<])", r"\1", text)
    before, words, after = simple(before), simple(words), simple(after)
    if section[start:end] in told:
        before = "… " if before.strip() else ""
        after = " …" if re.search(r"\w", after) else after
    told.add(section[start:end])
    if len(before) > 150:
        before = "… " + before[-120:].partition(" ")[2]
    if len(after) > 100:
        after = after[:80].rpartition(" ")[0] + " …"
    return "%s<b>%s</b>%s" % (shown(before.lstrip()), shown(words.strip(" ·")),
                              shown(after.rstrip()))


# ---- the pages

@cache
def known(path):
    """The text, the lines of names, and the titles of tests"""
    return path.read_text(), check_rules.names(path), \
        {test.name: test.title for test in read_tests(path)}


def evidence(rule):
    """The kind, path and name of each thing that checks a rule. A program
    that lacks a test has None."""
    lacks, nothing = check_rules.lacking(rule)
    for program in LOADED:
        if program in lacks and not nothing:
            yield program, None, None
        named = rule.get(program, "-")
        for one in named if named != "-" else ():
            file, _, name = one.partition("#")
            yield program, ROOT / file, name
    for one in rule.get("formal", []):
        file, _, name = one.partition("#")
        path = next(b / file for b in (HERE, VECTORS) if (b / file).is_file())
        kind = "shared case" if path.suffix == ".json" else \
            "proof" if path.suffix == ".lean" else \
            "model" if file.startswith(("test_", "tla/")) else "other check"
        yield kind, path, name


def is_tested(rule):
    """Whether a test of a program checks it, if only by a shared case"""
    lacks, _ = check_rules.lacking(rule)
    return any(rule.get(p) != "-" and p not in lacks for p in LOADED)


def checks(rule, told):
    """The lines on what checks a rule. told has what the page has told."""
    if check_rules.lacking(rule)[1]:
        yield "<li><b>Nothing checks this.</b>"
    for kind, path, name in evidence(rule):
        if not path:
            yield "<li>%s: <b>no test</b>" % kind
            continue
        text, lines, titles = known(path)
        file = path.relative_to(ROOT).as_posix()
        line = "<li>%s: " % kind
        if name:
            line += shown(titles.get(name) or
                          (name if path.suffix in (".hs", ".md")
                           else words(name)))
            note = (path, name) not in told and comment(path, text, lines[name])
            line += " – " + shown(note) if note else ""
            file += ":%d" % lines[name]
        told.add((path, name))
        yield "%s <small>%s</small>" % (line, file)
    if rule.get("gap"):
        yield "<li>Not checked: " + shown(plain(rule["gap"]))


def folded(summary, items):
    return ["<details><summary>%s</summary><ul>" % summary, *items,
            "</ul></details>"]


def chapter_page(chapter, rules):
    """The title of the document at this path, how many of its rules have no
    test, and its page"""
    parts = check_rules.headings(chapter)
    title = parts[0][1]
    by_section = defaultdict(list)
    for rule in rules:
        by_section[rule["section"]].append(rule)
    told, untested, contents, body = set(), [], [], []

    def add(section, text, quote):
        for rule in sorted(by_section[section],
                           key=lambda rule: text.find(plain(rule["text"]))):
            line, place = quote(plain(rule["text"]), text), ""
            if not is_tested(rule):
                place = "no-test-%d" % (len(untested) + 1)
                untested.append('<li>%s <a href="#%s">↓</a>' % (
                    re.sub("</?b>", "", line), place))
                place = ' id="%s"' % place
            body.extend(["<p%s>%s</p>" % (place, line),
                         "<ul>", *checks(rule, told), "</ul>"])

    waiting = []  # headings above, until a rule follows
    for level, heading, text in parts:
        waiting = [w for w in waiting if w[0] < level] + [(level, heading)]
        if anchor(heading) in by_section:
            for level, heading in waiting:
                if level > 1:
                    section = anchor(heading)
                    body.append('<h%d id="%s">%s</h%d>' % (
                        level, section, shown(heading), level))
                    contents.append(
                        '<li style="margin-left: %dem"><a href="#%s">%s</a>' % (
                            level - 2, section, shown(heading)))
            waiting = []
            add(anchor(heading), text,
                lambda rule, text: sentence(rule, text, told))
    for file in sorted(s for s in by_section if s.startswith("lean/")):
        body.append("<h2>Definitions in %s</h2>" % file)
        add(file, plain((HERE / file).read_text()), lambda rule, _: code(rule))

    head = ['<p><a href="index.html">All documents</a> · <small>%s</small></p>'
            % chapter.relative_to(ROOT).as_posix()]
    if untested:
        head += folded("%d of %d rules have no test" % (
            len(untested), len(rules)), untested)
    if len(contents) > 1:
        head += folded("Sections", contents)
    return title, len(untested), page(title, head + body)


AREAS = {"cli/": "ge", "Nodal/": "The app and the sync engine",
         "formalization/": "Proofs and models", "": "Everything else"}


def unnamed_page(files, named):
    """How many tests no rule names, and the page with them"""
    count, areas = 0, {title: [] for title in AREAS.values()}
    places = defaultdict(list)  # A golden test is a file, so it has a folder
    for path in files:
        for test in read_tests(path):
            place = path.parent if path.suffix == ".golden" else path
            places[place].append((path, test))
    for place, all_tests in places.items():
        called = {test.name for _, test in all_tests}

        def is_named(path, test):
            names = named[path]
            return "" in names \
                or not names.isdisjoint({test.name, *test.within}) \
                or not test.name and any(
                    known(path)[1][name] in range(*test.span)
                    for name in names - called)

        left = [one for one in all_tests if not is_named(*one)]
        if not left:
            continue
        count += len(left)
        name = place.relative_to(ROOT).as_posix()
        area = next(title for start, title in AREAS.items()
                    if name.startswith(start))
        lines = []
        several = len({test.group for _, test in left}) > 1
        group = None
        for path, test in left:
            if several and test.group != group:
                group = test.group
                if group and test.title != words(group.partition("_")[2]):
                    lines.append("</ul><h4>%s</h4><ul>" % shown(
                        words(group.partition("_")[2] or group)))
            lines.append("<li>%s <small>%s:%d</small>" % (
                shown(test.title), path.name, test.line))
        areas[area] += folded("%s: %d of %d" % (
            name, len(left), len(all_tests)), lines)
    body = ['<p><a href="index.html">All documents</a></p>',
            "<p>%d tests, by their files. “3 of 10” means that rules name the "
            "other 7. Many tests of ge get their names only while they run, "
            "so that one line here can stand for many of them.</p>" % count]
    for title, lines in areas.items():
        if lines:
            body += ["<h2>%s</h2>" % title, *lines]
    return count, page("Tests that no rule names", body)


def pages(files):
    """Each page of the list, by the name of its file"""
    text = SPEC.read_text()
    begin = text.index("\n## Chapters\n") + 1
    chapters = re.findall(r"\]\(storage-sync-next/([\w-]+)\.md\)", text[begin:])
    at = line_at(text, begin)
    for file in sorted(CHAPTERS.glob("*.md")):
        if file.stem not in chapters:
            error(SPEC, at, "the list of chapters lacks " + file.name)
    for file in sorted(CHAPTERS.glob("*.toml")):
        if file.stem not in chapters:
            error(file, 1, "is of no chapter in the list of chapters")

    index, found, named = [], {}, defaultdict(set)
    all_rules = all_untested = 0
    documents = [CHAPTERS / (chapter + ".md") for chapter in chapters
                 if chapter not in WITHOUT_RULES]
    documents += sorted(file.with_suffix(".md")
                        for file in GE_DOCS.glob("*.toml"))
    for document in documents:
        chapter, file = document.stem, document.with_suffix(".toml")
        if not file.is_file():
            error(document, 1, "has no file of rules")
            continue
        rules = check_rules.listed(file)["rule"]
        for rule in rules:
            for _, path, name in evidence(rule):
                if path:
                    named[path].add(name)
        title, untested, found[chapter] = chapter_page(document, rules)
        all_rules += len(rules)
        all_untested += untested
        index.append('<tr><td><a href="%s.html">%s</a><td>%d<td>%s' % (
            chapter, shown(title), len(rules), untested or ""))
    count, found[UNNAMED] = unnamed_page(files, named)
    found["index"] = page("The rules and their tests", [
        "<p>What storage and sync and the language of paths promise, and what "
        "checks it. Each rule is in bold, in its sentence of the document. "
        "Below it are the tests of ge and of the app with its sync engine. A "
        "shared case is one that the tests of both read. What follows a dash "
        "is the test's own comment.</p>",
        "<p>“No test” counts the rules that no test of either program checks. "
        "A few of them have a proof or a model.</p>",
        "<table><tr><th>Document<th>Rules<th>No test", *index,
        "<tr><th>All<th>%d<th>%d</table>" % (all_rules, all_untested),
        '<p><a href="%s.html">Tests that no rule names</a>: %d.</p>' % (
            UNNAMED, count),
        "<p>scripts/merge.sh makes these pages at each landing.</p>"])
    print("%d rules, %d without a test, %d tests that no rule names" % (
        all_rules, all_untested, count))
    return {name + ".html": text for name, text in found.items()}


def main():
    listed = subprocess.run(
        ["jj", "--ignore-working-copy", "file", "list"], cwd=ROOT, check=True,
        capture_output=True, text=True).stdout.splitlines()
    files = [ROOT / name for name in listed if (ROOT / name).is_file()]
    found = pages(files)
    if errors:
        print("\n".join(dict.fromkeys(errors)), file=sys.stderr)
        return 1
    if sys.argv[1:2] == ["--write"]:
        folder = pathlib.Path(sys.argv[2])
        folder.mkdir(parents=True, exist_ok=True)
        for old in folder.glob("*.html"):
            if old.name not in found:
                old.unlink()
        for name, text in found.items():
            (folder / name).write_text(text)
    return 0


if __name__ == "__main__":
    sys.exit(main())
