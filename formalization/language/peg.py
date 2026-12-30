"""Reads a parsing expression grammar, and parses texts with it.

It knows what syntax.peg uses, and nothing more: no left recursion.
"""
import functools
import re
import sys
import unicodedata

CLASSES = {
    "letter": lambda c: unicodedata.category(c)[0] in "LN",
    "blank": lambda c: unicodedata.category(c) == "Zs" or c in "\t\v\f",
    "space": lambda c: unicodedata.category(c) == "Zs" or c in "\t\v\f\n\r",
}
ESCAPES = {"n": "\n", "r": "\r", "t": "\t"}
TOKEN = re.compile(r"""
    (?P<space> (?:\s|\#[^\n]*)+ )
  | (?P<define> <- )
  | "(?P<text> (?:[^"\\]|\\.)* )"
  | \[(?P<set> (?:[^\]\\]|\\.)+ )\]
  | <(?P<named> \w+ )>
  | \{(?P<times> \d+(?:,\d+)? )\}
  | (?P<rule> \.\. | [\w-]+ )
  | (?P<sign> [/()&!*+?.] )
""", re.X)


class Node:
    """A rule that matched: its name, its text, and the rules in it"""
    def __init__(self, name, text, children):
        self.name, self.text, self.children = name, text, children

    def __repr__(self):
        return "%s%r" % (self.name, self.children or self.text)


def unescaped(text):
    return re.sub(r"\\(.)", lambda m: ESCAPES.get(m[1], m[1]), text)


def members(text):
    """The characters and ranges of a set"""
    parts = [(unescaped(a), unescaped(b or a)) for a, b in
             re.findall(r"(\\.|[^\\])(?:-(\\.|[^\\]))?", text)]
    return lambda c: any(a <= c <= b for a, b in parts)


class Grammar:
    """rules maps each name to an expression, a tuple that begins with its
    kind. The rules in silent give no nodes."""
    def __init__(self, text, silent=()):
        self.silent = silent
        self.tokens, at = [], 0
        while at < len(text):
            match = TOKEN.match(text, at)
            if not match:
                raise ValueError("can't read %r" % text[at:at + 20])
            at = match.end()
            if match.lastgroup != "space":
                self.tokens.append((match.lastgroup, match[match.lastgroup]))
        self.rules = {}
        while self.tokens:
            _, name = self.tokens.pop(0)
            assert self.tokens.pop(0)[0] == "define", name
            assert name not in self.rules, name
            self.rules[name] = self.choice()
        used = set()
        for expression in self.rules.values():
            walk(expression, lambda e: e[0] == "rule" and used.add(e[1]))
        if used - self.rules.keys():
            raise ValueError("no rules %s" % (used - self.rules.keys()))

    def choice(self):
        sides = [self.sequence()]
        while self.tokens[:1] == [("sign", "/")]:
            self.tokens.pop(0)
            sides.append(self.sequence())
        return ("choice", *sides) if len(sides) > 1 else sides[0]

    def sequence(self):
        parts = []
        while self.tokens and self.tokens[0] not in (
                ("sign", "/"), ("sign", ")")) \
                and self.tokens[1:2] != [("define", "<-")]:
            parts.append(self.item())
        return ("sequence", *parts)

    def item(self):
        kind, text = self.tokens.pop(0)
        if (kind, text) in (("sign", "&"), ("sign", "!")):
            return ("ahead" if text == "&" else "not", self.item())
        if kind == "text":
            found = ("text", unescaped(text))
        elif kind == "set":
            inverted = text.startswith("^")
            found = ("one", members(text[inverted:]), inverted, text)
        elif kind == "named":
            found = ("one", CLASSES[text], False, "<%s>" % text)
        elif kind == "rule":
            found = ("rule", text)
        elif text == ".":
            found = ("one", lambda _: True, False, ".")
        else:
            assert text == "(", text
            found = self.choice()
            assert self.tokens.pop(0) == ("sign", ")")
        bounds = {"*": (0, None), "+": (1, None), "?": (0, 1)}
        if self.tokens and self.tokens[0][0] == "times":
            low, _, high = self.tokens.pop(0)[1].partition(",")
            return ("repeat", found, int(low), int(high or low))
        if self.tokens and self.tokens[0][1] in bounds \
                and self.tokens[0][0] == "sign":
            return ("repeat", found, *bounds[self.tokens.pop(0)[1]])
        return found

    def parse(self, text, start):
        """The node of the rule at the beginning of the text, or None"""
        sys.setrecursionlimit(20000)

        @functools.lru_cache(None)
        def rule(name, at):
            found = match(self.rules[name], at)
            return found and (found[0], [] if name in self.silent else [
                Node(name, text[at:found[0]], found[1])])

        def match(expression, at):
            """Where the match ends, and its nodes"""
            kind, *of = expression
            if kind == "rule":
                return rule(of[0], at)
            if kind == "text":
                return (at + len(of[0]), []) if text.startswith(of[0], at) \
                    else None
            if kind == "one":
                return (at + 1, []) if at < len(text) and \
                    of[0](text[at]) != of[1] else None
            if kind == "ahead":
                return (at, []) if match(of[0], at) else None
            if kind == "not":
                return None if match(of[0], at) else (at, [])
            if kind == "choice":
                return next(filter(None, (match(e, at) for e in of)), None)
            nodes = []
            if kind == "sequence":
                for one in of:
                    found = match(one, at)
                    if not found:
                        return None
                    at, nodes = found[0], nodes + found[1]
                return at, nodes
            one, low, high = of
            count = 0
            while count != high:
                found = match(one, at)
                if not found or found[0] == at:
                    break
                at, count = found[0], count + 1
                nodes = nodes + found[1]
            return (at, nodes) if count >= low else None

        found = rule(start, 0)
        return found and found[1][0]


def walk(expression, see):
    see(expression)
    for part in expression[1:]:
        if isinstance(part, tuple):
            walk(part, see)
