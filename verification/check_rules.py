#!/usr/bin/env python3
"""Which rule of the specification is checked by what.

    python3 verification/check_rules.py            checks the files, and counts
    python3 verification/check_rules.py --gaps     lists what nothing covers

rules/<chapter>.toml belongs to docs/storage-sync-next/<chapter>.md:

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

formal are proofs, models and test vectors, relative to verification/ or to
docs/storage-sync-vectors/. ge and app are tests of the two programs. "-" there
says that the rule doesn't concern the program. Vectors that a program's tests
load count for it, so they needn't be named again.

The words are those of the chapter, so a rule that changes makes this fail
until somebody has looked at its evidence again. So does evidence that is gone.
Every section needs a rule or a reason to skip it.

Some rules are stated in the comments of a proof instead, and the chapter names
the definition. Then section is the file, such as "lean/Clock.lean", and the
chapter has to link to it.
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
KEYS = {"section", "text", "formal", "ge", "app", "gap"}


def plain(text):
    return " ".join(text.split())


def anchor(heading):
    kept = re.sub(r"[^\w\- ]", "", heading.strip().lower())
    return kept.replace(" ", "-")


def sections(chapter):
    """The text of each section by its anchor, without its subsections. The
    text before the first heading of level 2 has the anchor of the title."""
    found, name, fence = {}, None, False
    for line in chapter.read_text().splitlines():
        fence ^= line.startswith("```")
        heading = None if fence else re.match("#+ (.*)", line)
        if heading:
            name = anchor(heading[1])
            found[name] = ""
        elif name:
            found[name] += line + "\n"
    return {n: plain(t) for n, t in found.items() if t.strip()}


def comments(path):
    """The words of a proof's comments"""
    found = re.findall(r"/-[-!]?([\s\S]*?)-/|--(.*)", path.read_text())
    return plain(" ".join(a or b for a, b in found))


def names(path):
    """What a file of evidence has that can be named"""
    text = path.read_text()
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
        return found
    pattern = {
        ".lean": r"^(?:theorem|def|structure|inductive) (\S+)",
        ".py": r"^ *(?:def|class) (\w+)",
        ".swift": r"\bfunc (\w+)",
        ".hs": r'"((?:[^"\\]|\\.)*)"',
        ".tla": r"^(\w+)(?:\(.*?\))? *==",
    }.get(path.suffix)
    if path.suffix == ".hs":
        # A quote as a character begins no string, and a string can go on in
        # the next line.
        text = re.sub(r"'\\?\"'", "' '", text)
        text = re.sub(r"\\\s+\\", "", text)
    return set(re.findall(pattern, text, re.M)) if pattern else set()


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

    for file in sorted((HERE / "rules").glob("*.toml")):
        chapter = sections(CHAPTERS / (file.stem + ".md"))
        links = (CHAPTERS / (file.stem + ".md")).read_text()
        listed = tomllib.loads(file.read_text())
        seen = set()
        for skipped in listed.get("skip", ()):
            seen.add(skipped["section"])
            if skipped["section"] not in chapter or not skipped.get("why"):
                errors.append("%s: skips %s without a reason, or it is gone"
                              % (file.stem, skipped["section"]))
        for rule in listed["rule"]:
            section, text = rule["section"], plain(rule["text"])
            where = "%s#%s: %s" % (file.stem, section, text[:60])
            seen.add(section)
            if set(rule) - KEYS:
                errors.append("%s: unknown keys" % where)
            if section.startswith("lean/"):
                if "/verification/%s)" % section not in links:
                    errors.append("%s: the chapter has no link" % where)
                if not (HERE / section).is_file() or \
                        text not in comments(HERE / section):
                    errors.append("%s: not in its comments" % where)
            elif text not in chapter.get(section, ""):
                errors.append("%s: not in the chapter" % where)
            formal = rule.get("formal", [])
            for one in formal:
                exists(where, one, (HERE, VECTORS))
            vectors = {f.partition("#")[0] for f in formal}
            lacks = []
            if not formal:
                lacks.append("formal")
            for program, loaded in LOADED.items():
                tests = rule.get(program, [])
                if tests == "-":
                    continue
                for one in tests:
                    exists(where, one, (ROOT,))
                if not tests and not vectors & loaded:
                    lacks.append(program)
            counts["rules"] += 1
            for kind in lacks:
                counts["without " + kind] += 1
            nothing = "app" in lacks and "formal" in lacks if \
                rule.get("ge") == "-" else "ge" in lacks and \
                "formal" in lacks and ("app" in lacks or
                                       rule.get("app") == "-")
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
