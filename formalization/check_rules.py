#!/usr/bin/env python3
"""Which rule of the specification is checked by what.

    python3 formalization/check_rules.py            checks the files, and counts
    python3 formalization/check_rules.py --gaps     lists what nothing covers

docs/storage-sync-next/<chapter>.toml belongs to <chapter>.md beside it:

    [[rule]]
    section = "node-data"         # the anchor of the rule's section
    text = "words of the rule"    # as they are in the chapter
    formal = ["lean/Graph.lean#convergence"]
    ge = ["cli/src/DAL/Log/StoreSpec.hs#a test's description"]
    app = ["Nodal/GraphKit/Tests/GraphLogStoreTests/LogStoreTests.swift#anyOrder"]
    gap = "what of the rule nothing checks"

    [[skip]]
    section = "scope"
    why = "It states no behaviour."

cli/docs/<name>.toml belongs to <name>.md in the same way. Its rules are only
about ge, so they have no app. An example in the document is evidence too:
check-examples.py runs it. Its name is the command after the $.

formal are proofs, models and test vectors, relative to formalization/ or to
docs/storage-sync-vectors/. ge and app are tests of the two programs. "-" there
says that the rule doesn't concern the program. Vectors that a program's tests
load count for it, so they needn't be named again.

The words are those of the chapter, so a rule that changes makes this fail
until somebody has looked at its evidence again. So does evidence that is gone.
Every section needs a rule or a reason to skip it.

Some rules are definitions in a Lean file instead, which the chapter names. Then
section is the file, such as "lean/Clock.lean", and the words are lines of the
definition. The chapter has to link to the file.
"""

import json
import pathlib
import re
import sys
import tomllib
from collections import Counter

HERE = pathlib.Path(__file__).resolve().parent
ROOT = HERE.parent
CHAPTERS = ROOT / "docs/storage-sync-next"
VECTORS = ROOT / "docs/storage-sync-vectors"
# The vectors that the tests of each program load
LOADED = {
    "ge": {"merge.json", "operations.json", "change-ids.json",
           "cbor-and-clocks.json", "encryption.json", "label-texts.json",
           "system-nodes.json", "writer-tags.json", "types.json"},
    "app": {"merge.json", "operations.json", "change-ids.json",
            "cbor-and-clocks.json", "encryption.json", "label-texts.json",
            "system-nodes.json", "writer-tags.json", "types.json"},
}
# Rules that only ge has
GE_DOCS = ROOT / "cli/docs"
KEYS = {"section", "text", "formal", "ge", "app", "gap"}


def plain(text):
    return " ".join(text.split())


def anchor(heading):
    kept = re.sub(r"[^\w\- ]", "", heading.strip().lower())
    return kept.replace(" ", "-")


def listed(file):
    """What a file of rules has"""
    found = tomllib.loads(file.read_text())
    if file.parent == GE_DOCS:
        for rule in found["rule"]:
            rule["app"] = "-"
    return found


def headings(chapter):
    """The level, title and text of each section, without its subsections"""
    found, fence = [], False
    for line in chapter.read_text().splitlines():
        fence ^= line.startswith("```")
        heading = None if fence else re.match("(#+) (.*)", line)
        if heading:
            found.append((len(heading[1]), heading[2].strip(), []))
        elif found:
            found[-1][2].append(line)
    return [(level, title, plain("\n".join(lines)))
            for level, title, lines in found]


def sections(chapter):
    """The text of each section by its anchor. The text before the first
    heading of level 2 has the anchor of the title."""
    return {anchor(title): text for _, title, text in headings(chapter)
            if text}


HASKELL_STRING = r'"((?:\\\s+\\|[^"\\]|\\.)*)"'


def without_quotes(haskell):
    """The text without quotes as characters, which begin no string"""
    return re.sub(r"'(\\?\")'", lambda quote: "'%*s'" % (len(quote[1]), ""),
                  haskell)


def names(path):
    """What a file of evidence has that can be named, with its line"""
    text = path.read_text()

    def lines(pattern, text):
        found, line, end = {}, 1, 0
        for match in re.finditer(pattern, text, re.M):
            line += text.count("\n", end, match.start(1))
            end = match.start(1)
            found.setdefault(match[1], line)
        return found

    if path.suffix == ".json":
        found = set()

        def walk(v):
            if isinstance(v, dict):
                if isinstance(v.get("name"), str):
                    found.add(v["name"])
                found.update(v)
                v = v.values()
            if not isinstance(v, str) and hasattr(v, "__iter__"):
                for one in v:
                    walk(one)
        walk(json.loads(text))
        # A key can have the name of a case too, which then is meant.
        at = lines(r'"((?:[^"\\]|\\.)*)" *:', text) | \
            lines(r'"name": *"((?:[^"\\]|\\.)*)"', text)
        return {name: at.get(json.dumps(name)[1:-1], 1) for name in found}
    pattern = {
        ".lean": r"^(?:theorem|def|structure|inductive) (\S+)",
        ".py": r"^ *(?:def|class) (\w+)",
        ".swift": r"\bfunc (\w+)",
        ".hs": HASKELL_STRING,
        ".md": r"^\$ (.+)",
        ".peg": r"^([\w-]+) +<-",
        ".tla": r"^(\w+)(?:\(.*?\))? *==",
    }.get(path.suffix)
    if path.suffix == ".hs":
        # A string can go on in the next line.
        return {re.sub(r"\\\s+\\", "", name): line for name, line in
                lines(pattern, without_quotes(text)).items()}
    return lines(pattern, text) if pattern else {}


def lacking(rule):
    """The kinds of evidence that a rule lacks, and whether it has none"""
    formal = rule.get("formal", [])
    lacks = [] if formal else ["formal"]
    vectors = {one.partition("#")[0] for one in formal}
    for program, loaded in LOADED.items():
        if not rule.get(program) and not vectors & loaded:
            lacks.append(program)
    concerned = {"formal"} | {p for p in LOADED if rule.get(p) != "-"}
    return lacks, set(lacks) == concerned


def main():
    errors, known, counts, gaps = [], {}, Counter(), []

    def exists(where, one, bases):
        file, _, name = one.partition("#")
        path = next((b / file for b in bases if (b / file).is_file()), None)
        if path is None:
            errors.append("%s: no file %s" % (where, file))
            return
        if path not in known:
            known[path] = names(path)
        if name and name not in known[path]:
            errors.append("%s: %s has no %s" % (where, file, name))

    for file in sorted(CHAPTERS.glob("*.toml")) + sorted(GE_DOCS.glob("*.toml")):
        chapter = sections(file.with_suffix(".md"))
        links = file.with_suffix(".md").read_text()
        read = listed(file)
        seen = set()
        for skipped in read.get("skip", ()):
            seen.add(skipped["section"])
            if skipped["section"] not in chapter or not skipped.get("why"):
                errors.append("%s: skips %s without a reason, or it is gone"
                              % (file.stem, skipped["section"]))
        for rule in read["rule"]:
            section, text = rule["section"], plain(rule["text"])
            where = "%s#%s: %s" % (file.stem, section, text[:60])
            seen.add(section)
            if set(rule) - KEYS:
                errors.append("%s: unknown keys" % where)
            if section.startswith("lean/"):
                if "/formalization/%s)" % section not in links:
                    errors.append("%s: the chapter has no link" % where)
                if not (HERE / section).is_file() or \
                        text not in plain((HERE / section).read_text()):
                    errors.append("%s: not in the file" % where)
            elif text not in chapter.get(section, ""):
                errors.append("%s: not in the chapter" % where)
            for one in rule.get("formal", []):
                exists(where, one, (HERE, VECTORS))
            for program in LOADED:
                if rule.get(program) != "-":
                    for one in rule.get(program, []):
                        exists(where, one, (ROOT,))
            lacks, nothing = lacking(rule)
            counts["rules"] += 1
            for kind in lacks:
                counts["without " + kind] += 1
            if nothing:
                counts["without any"] += 1
            if lacks or rule.get("gap"):
                gaps.append("%s\n    lacks: %s%s" % (
                    where, "everything" if nothing
                    else ", ".join(lacks) or "a part",
                    "\n    " + plain(rule["gap"]) if rule.get("gap")
                    else ""))
        for section in chapter.keys() - seen:
            errors.append("%s#%s: no rule" % (file.stem, section))
    if "--gaps" in sys.argv[1:]:
        print("\n".join(gaps))
    print(", ".join("%d %s" % (n, what) for what, n in counts.items()))
    print("\n".join(errors), file=sys.stderr)
    return bool(errors)


if __name__ == "__main__":
    sys.exit(main())
