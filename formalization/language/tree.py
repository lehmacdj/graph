#!/usr/bin/env python3
"""What a command line means as a tree, after syntax.peg.

    tree.py 'ls a/b'          prints the tree of a line, or null
    tree.py --write           writes shared/syntax.json, from the lines in it
    tree.py --random N SEED   writes N random lines and their trees to stdout

A command is a list of its first name, its options and its arguments. A path is
a list of an operator, or of a word that says what kind of step it is, and what
belongs to it.
"""
import json
import pathlib
import random
import re
import sys

import peg

HERE = pathlib.Path(__file__).resolve().parent
SHARED = HERE.parents[1] / "shared"
GRAMMAR = peg.Grammar((HERE / "syntax.peg").read_text(), silent={
    "_", "..", "break", "end", "digit", "word-char", "user", "url-char"})
NODES = {n["name"]: n["id"] for n in
         json.loads((SHARED / "system-nodes.json").read_text())["nodes"]}
ORIGIN = "0" * 12
SHORT = dict(zip("abfnrtv", "\a\b\f\n\r\t\v"))
ASCII = ("NUL SOH STX ETX EOT ENQ ACK BEL BS HT LF VT FF CR SO SI DLE DC1 DC2 "
         "DC3 DC4 NAK SYN ETB CAN EM SUB ESC FS GS RS US SP").split()


class Refused(Exception):
    """A line that the grammar takes and that isn't a command"""


def character(node):
    text = node.text
    empty = len(node.children) - text.startswith("\\")
    if empty and len(text) > 10:
        raise Refused("too long for one character")
    text = text[:len(text) - 2 * empty]
    if text[0] != "\\":
        return text
    text = text[1:]
    if text in ASCII or text == "DEL":
        return chr(ASCII.index(text) if text in ASCII else 127)
    if text[0] == "^":
        return chr(ord(text[1]) - 64)
    if text[0] not in "xXoO0123456789":
        return SHORT.get(text, text)
    base = {"x": 16, "o": 8}.get(text[0].lower(), 10)
    code = int(text[base != 10:], base)
    if code > 0x10ffff:
        raise Refused("no such character")
    # A text has no surrogates.
    return chr(0xfffd if 0xd800 <= code < 0xe000 else code)


def words(node):
    """The text of a word or string"""
    return node.text if node.name == "word" else \
        "".join(character(c) for c in node.children)


def number(node):
    digits = int(re.sub("[^0-9]", "", node.text))
    return -digits if node.children else digits


def label(node):
    first, *more = node.children
    if first.name == "member":
        return [None, NODES["."]]
    return [words(first)] + [identity(n) for n in more]


def identity(node):
    return node.children[0].text


def chain(operator, parts):
    found = path(parts[0])
    for part in parts[1:]:
        found = [operator, found, path(part)]
    return found


def path(node):
    name, inside = node.name, node.children
    if name in ("one", "step"):
        return path(inside[0])
    if name == "path":
        sign = {"either": "|", "shared": "++", "union": "+"}
        if len(inside) == 1:
            return path(inside[0])
        return chain(sign[inside[1].name],
                     [inside[0]] + [n.children[0] for n in inside[1:]])
    if name in ("fork", "steps"):
        return chain("&" if name == "fork" else "/", inside)
    if name == "reverse":
        return ["~", path(inside[0])]
    if name == "node":
        return ["node", identity(node)]
    if name == "tagged-node":
        return ["/", ["node", NODES["tags"]], ["label", *label(inside[0])]]
    if name == "label":
        return ["label", *label(node)]
    if name == "label-by-id":
        return ["label", None, identity(inside[0])]
    if name == "origin":
        return ["node", ORIGIN]
    if name == "system-nodes":
        return ["node", NODES["system-nodes"]]
    if name == "excluded":
        return ["not", *sorted({identity(n) for n in inside})]
    if name == "regex":
        # Python's patterns are nearly those of PCRE.
        try:
            re.compile(inside[0].text)
        except re.error:
            raise Refused("no pattern") from None
        return ["regex", inside[0].text]
    if name == "url":
        return ["url", inside[0].text]
    if name in ("history", "last"):
        return ["history", number(inside[0]) if inside else 1]
    if name in ("targets", "all"):
        return [name, path(inside[0])]
    if name == "override":
        settings = inside[0].children if len(inside) == 2 else []
        return ["override", {n.name: n.children[-1].text for n in settings},
                path(inside[-1])]
    return [name]  # stay, any, never


FLAGS = {"mg": ["yes"], "rm": ["dry-run"], "rmnf": ["dry-run"],
         "fix": ["dry-run"], "gc": ["tagged"], "rn": ["all-parents"],
         "alias": ["all-parents"]}


def argument(node):
    name, inside = node.name, node.children
    if name == "times":
        return sorted({n.name for n in inside}) or ["modified"]
    if name == "mode":
        return node.text.strip()
    if name == "repairs":
        limits = [n for n in inside if n.name in ("unlimited", "positive")]
        if not limits:
            return None
        if limits[0].name == "unlimited":
            return "unlimited"
        limit = number(limits[0])
        if limit >= 1 << 63:
            raise Refused("too many repairs")
        return limit
    if name in ("merged", "kept"):
        return [name, path(next(n for n in inside if n.name == "path"))]
    if name == "version":
        return ["version", inside[0].text]
    if name == "damaged":
        return next(n for n in inside if n.name == "id").text
    if name == "plain-label":
        return words(inside[0])
    if name == "label":
        return label(node)
    if name == "rest":
        return node.text
    if name == "number":
        return number(node)
    if name == "term":
        return term(node)
    return path(node)


def term(node):
    """The tree of a command, or of those between braces"""
    inside = node.children[0]
    if inside.name == "commands":
        return commands(inside)
    command = inside.children[0]
    name, given = command.name, command.children
    flags = FLAGS.get(name, [])
    found = [name, *(any(n.name == f for n in given) for f in flags)]
    arguments = [argument(n) for n in given if n.name not in flags]
    if name == "ls" and len(arguments) == 1:
        arguments.append(["any"])
    if name == "resolve" and len(arguments) == 1:
        arguments.insert(0, "query")
    if name == "fix":
        arguments = sorted(set(arguments))
    if name in ("cat", "vi", "split", "show-image") and not arguments:
        arguments = [None]
    return found + arguments


def commands(node):
    found, at = [], node.children[-1]
    while at:
        found.append(term(at.children[0]))
        at = next((n for n in at.children if n.name == "sequence"), None)
    return found[0] if len(found) == 1 else ["then", *found]


def tree(line):
    """The tree of a command line, or None if it isn't one"""
    found = GRAMMAR.parse(line, "line")
    try:
        return found and commands(found.children[0])
    except Refused:
        return None


def cases(lines):
    return "[\n%s\n]\n" % ",\n".join(
        "  " + json.dumps({"line": line, "tree": tree(line)},
                          ensure_ascii=False) for line in lines)


PIECES = (
    "a b c a.b it's é x-1 2 . .. --keep --yes --dry-run --created --modified "
    "--max-repairs --mode --tagged --all-parents --allow-orphans unlimited 5 "
    "007 0 query raw @ @000000000001 @abc @0000000000012 *@000000000001 * "
    "a@000000000002 #a #. #\"b\\\"c\" \"a\\tb\" \"\" \"\\233\" \"\\x41g\" "
    "\"\\SOH\" \"\\^A\" \"\\o17\" \"\\q\" \"a\\&\" \"\\0000000065\" %never "
    "%origin %system-nodes %last %history(2) %history(-1) %history( %targets( "
    "%all( %override({plus=shared}, %override({label-texts=wait,plus=relational}, "
    "%override({}, %neverx !{@000000000001} !{@000000000002,@000000000001,} !{} "
    "regex:\"^a|b\" regex:'a\"' http://a.b/c?d=e HTTPS://u@x.y http: "
    "https://a.b;c ( ) ( ) / & | + ++ ~ ~ / & | + ; ; { } { } ^deleted ^3f ^ ^x "
    "000000000001.json @000000000001.json").split() + ["\n", "\r\n", "\t", "\xa0"]
NAMES = ("cd ls preview resolve d mk mg tag t text mkt describe desc rm rmnf at "
         "dedup dd nid :debug :d cat show-image si :import :i gc check-types fsck "
         "fix mv rn cp alias clone cl vi split set-data sd swap-data swd back"
         ).split()


def derived(expression, chance, depth=0):
    """A random text of the grammar, mostly: look-ahead is not heeded"""
    kind, *of = expression

    def again(e):
        return derived(e, chance, depth + 1)

    if kind == "rule":
        special = {"_": ["", "", " "], "..": [" "],
                   "word": ["a", "b", "it's", "x.y", "é"],
                   "id": ["000000000001", "000000000002"],
                   "url-char": "ab.%:", "rest": ["x; y}", "a "],
                   "pattern": ["^a$", "a|b", ""],
                   "pattern-in-apostrophes": ["a", "\""]}
        if of[0] in special:
            return chance.choice(special[of[0]])
        if of[0] == "one" and depth > 60:
            return "a"
        return again(GRAMMAR.rules[of[0]])
    if kind == "text":
        return of[0]
    if kind == "one":
        return "" if of[2] == "." else chance.choice(
            [c for c in map(chr, range(33, 127)) if of[0](c) != of[1]])
    if kind in ("ahead", "not"):
        return ""
    if kind == "choice":
        return again(chance.choice(of))
    if kind == "sequence":
        return "".join(map(again, of))
    one, low, high = of
    count = low
    while count != high and chance.random() < 0.3:
        count += 1
    return "".join(again(one) for _ in range(count))


def random_lines(count, seed):
    """A third each: texts of the grammar, those with a few characters changed,
    and pieces put side by side"""
    chance = random.Random(seed)
    for n in range(count):
        if n % 3 == 2:
            yield chance.choice(NAMES) + " " + "".join(
                chance.choice(PIECES) + chance.choice(["", " "])
                for _ in range(chance.randint(0, 7)))
            continue
        line = derived(("rule", "commands"), chance)[:300]
        for _ in range(chance.randint(1, 2) if n % 3 else 0):
            at = chance.randint(0, len(line))
            line = line[:at] + chance.choice(
                ["", *"/&|+~@*.;{}()\"' -^#%\\=,1a\n"]
            ) + line[at + chance.randint(0, 1):]
        yield line


def main():
    if sys.argv[1:2] == ["--write"]:
        file = SHARED / "syntax.json"
        lines = [case["line"] for case in json.loads(file.read_text())]
        file.write_text(cases(lines))
    elif sys.argv[1:2] == ["--random"]:
        print(cases(random_lines(*map(int, sys.argv[2:]))), end="")
    else:
        print(json.dumps(tree(sys.argv[1]), ensure_ascii=False))


if __name__ == "__main__":
    main()
