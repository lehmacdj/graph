#!/usr/bin/env python3
"""The rules of the specification with the tests that check them, to read.

    python3 formalization/reading_list.py            checks that it can be made
    python3 formalization/reading_list.py --write    writes docs/reading-list/

scripts/merge.sh does both. Nobody else needs to: elsewhere than on main, what
is in docs/reading-list/ can be out of date.

What this can't read or place is an error, so that no test is left out in
silence. It takes for granted that check_rules.py passes.
"""

import json
import re
import subprocess
import sys
from collections import defaultdict, namedtuple
from functools import cache

import check_rules
from check_rules import (CHAPTERS, GE_DOCS, HASKELL_STRING, HERE, LOADED, ROOT,
                         VECTORS, anchor, plain)

LIST = ROOT / "docs/reading-list"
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


# ---- writing Markdown

def escaped(text):
    """Text in which only code between backticks is Markdown"""
    return "".join(
        part if i % 2 else re.sub(r"([\\`*_\[\]<>~#|])", r"\\\1", part)
        for i, part in enumerate(re.split(r"(`[^`]+`)", text)))


def link(title, path, line=None):
    target = path.relative_to(ROOT).as_posix()
    return "[%s](../../%s%s)" % (escaped(title), target,
                                 "#L%d" % line if line else "")


def code(text):
    return "<b>`` %s ``</b>" % text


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
    return "%s<b>%s</b>%s" % (escaped(before.lstrip()),
                              escaped(words.strip(" ·")),
                              escaped(after.rstrip()))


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
        yield "- **Nothing checks this.**"
    for kind, path, name in evidence(rule):
        if not path:
            yield "- %s: **no test**" % kind
            continue
        text, lines, titles = known(path)
        file = path.relative_to(ROOT).as_posix()
        title, note, line = file, "", lines[name] if name else None
        if name:
            title = titles.get(name) or \
                (name if path.suffix in (".hs", ".md") else words(name))
            if name not in titles and path.suffix != ".json":
                title += ", in " + file
            if (path, name) not in told:
                note = comment(path, text, line)
        told.add((path, name))
        yield "- %s: %s%s" % (kind, link(title, path, line),
                              " – " + escaped(note) if note else "")
    if rule.get("gap"):
        yield "- Not checked: " + escaped(plain(rule["gap"]))


def folded(summary, lines):
    return ["<details><summary>%s</summary>" % summary, "", *lines, "",
            "</details>", ""]


def chapter_page(chapter, rules):
    """The title of the document at this path, how many of its rules have no
    test, and the lines of its page"""
    source = "../../" + chapter.relative_to(ROOT).as_posix()
    parts = check_rules.headings(chapter)
    title = parts[0][1]
    by_section = defaultdict(list)
    for rule in rules:
        by_section[rule["section"]].append(rule)
    told, untested, contents, body = set(), [], [], []

    def add(section, text, shown):
        for rule in sorted(by_section[section],
                           key=lambda rule: text.find(plain(rule["text"]))):
            line = shown(plain(rule["text"]), text)
            if not is_tested(rule):
                untested.append("- %s [↓](#no-test-%d)" % (
                    re.sub("</?b>", "", line), len(untested) + 1))
                line = '<a name="no-test-%d"></a>%s' % (len(untested), line)
            body.extend([line, "", *checks(rule, told), ""])

    waiting = []  # headings above, until a rule follows
    for level, heading, text in parts:
        waiting = [w for w in waiting if w[0] < level] + [(level, heading)]
        if anchor(heading) in by_section:
            for level, heading in waiting:
                if level > 1:
                    section = anchor(heading)
                    body += ["%s [%s](%s#%s)" % (
                        "#" * level, heading, source, section), ""]
                    contents.append("%s- [%s](#%s)" % (
                        "  " * (level - 2), heading, section))
            waiting = []
            add(anchor(heading), text,
                lambda rule, text: sentence(rule, text, told))
    for file in sorted(s for s in by_section if s.startswith("lean/")):
        body += ["## Definitions in " + link(file, HERE / file), ""]
        add(file, plain((HERE / file).read_text()), lambda rule, _: code(rule))

    head = ["# " + title, "",
            "[The document](%s) · [All documents](README.md)" % source, ""]
    if untested:
        head += folded("%d of %d rules have no test" % (
            len(untested), len(rules)), untested)
    if len(contents) > 1:
        head += folded("Sections", contents)
    return title, len(untested), head + body


AREAS = {"cli/": "ge", "Nodal/": "The app and the sync engine",
         "formalization/": "Proofs and models", "": "Everything else"}


def unnamed_page(files, named):
    """How many tests no rule names, and the lines of the page with them"""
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
                    lines += ["", "**%s**" % escaped(
                        words(group.partition("_")[2] or group)), ""]
            lines.append("- " + link(test.title, path, test.line))
        areas[area] += folded("%s: %d of %d" % (
            name, len(left), len(all_tests)), lines)
    page = ["# Tests that no rule names", "",
            "[All chapters](README.md)", "",
            "%d tests, by their files. “3 of 10” means that rules name the "
            "other 7. Many tests of ge get their names only while they run, "
            "so that one line here can stand for many of them." % count, ""]
    for title, lines in areas.items():
        if lines:
            page += ["## " + title, "", *lines]
    return count, page


def pages(files):
    """The text of each file of the list, by its name"""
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
        title, untested, lines = chapter_page(document, rules)
        found[chapter] = lines
        all_rules += len(rules)
        all_untested += untested
        index.append("| [%s](%s.md) | %d | %s |" % (
            title, chapter, len(rules), untested or ""))
    count, found[UNNAMED] = unnamed_page(files, named)
    found["README"] = [
        "# The rules and their tests", "",
        "What storage and sync and the language of paths promise, and what "
        "checks it. Each rule is in bold, in its sentence of the document. "
        "Below it are the tests of ge and of the app with its sync engine. A "
        "shared case is one that the tests of both read. What follows a dash is the "
        "test's own comment.",
        "",
        "“No test” counts the rules that no test of either program checks. A "
        "few of them have a proof or a model.", "",
        "| Document | Rules | No test |", "| --- | ---: | ---: |", *index,
        "| **All** | **%d** | **%d** |" % (all_rules, all_untested), "",
        "[Tests that no rule names](%s.md): %d." % (UNNAMED, count), "",
        "scripts/merge.sh makes these pages at each landing. Don't edit them."]
    print("%d rules, %d without a test, %d tests that no rule names" % (
        all_rules, all_untested, count))
    return {name + ".md": "\n".join(lines).rstrip() + "\n"
            for name, lines in found.items()}


def main():
    listed = subprocess.run(
        ["jj", "--ignore-working-copy", "file", "list"], cwd=ROOT, check=True,
        capture_output=True, text=True).stdout.splitlines()
    files = [ROOT / name for name in listed if (ROOT / name).is_file()]
    found = pages(files)
    if errors:
        print("\n".join(dict.fromkeys(errors)), file=sys.stderr)
        return 1
    if sys.argv[1:] == ["--write"]:
        LIST.mkdir(exist_ok=True)
        for old in LIST.glob("*.md"):
            if old.name not in found:
                old.unlink()
        for name, text in found.items():
            (LIST / name).write_text(text)
    return 0


if __name__ == "__main__":
    sys.exit(main())
