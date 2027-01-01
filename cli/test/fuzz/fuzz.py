#!/usr/bin/env python3
"""Run ge on random graphs and command lines, and check what must hold.

usage: fuzz.py [--count N] [--start I] [--seed S] [--kind KIND] [--size SIZE]
               [--store STORE] [--old PATH] [--jobs J] [--bin PATH] [--out DIR]
       fuzz.py --case I [--seed S] [--kind KIND] [--size SIZE] [--store STORE]
               [--old PATH] [--bin PATH]

Run it after changing the path language or a command. Without --bin it
runs the ge that "stack build" installed last in cli/.stack-work. ge
coordinates its file access through a system service, so this does not work
in a sandbox. The graphs and ge's own data (the REPL's history) are in a
temporary directory, which is removed at the end. The findings are printed
and written to findings.jsonl in --out, or else in a new temporary directory.

A case is made from its number, --seed, --kind and --size alone (and this
file), so --case I with the same options runs a case again and prints all
that its first run of ge printed. A finding shows its graph and line as
docs/check-examples.py --run takes them, which is the way to make the
example smaller by hand; only labels with a quote or a line break, data,
tags and damage cannot be given to it.

Each case is run on a graph of node files and on a SQLite graph, which ge
imports from the node files; --store files or sqlite runs only one. A SQLite
graph has no damage. We read it as the node files that would hold the same, so
that the checks are the same. --old runs the line with another ge too.

The kinds of case: line (one to three commands), mk, at, ls (compared with
the reference evaluator below), session (many lines typed into one REPL) and
garble (a line with a few characters changed). Some graphs have random ids,
strange labels, or one piece of damage. What is checked, by the name that a
finding has:

  runs       exit code 0 or 1, and no internal error in the output, of every
             run of ge that the other checks make
  whole      no command damages a graph: every edge is recorded at both of
             its nodes, by our reading of the files and by fsck
  fix        after fix, fsck finds nothing that fix did not say it left
  unchanged  a command that failed, only reads or says "nothing was changed"
             changed nothing; of a line or an at that failed, exactly what
             ran before the failure stays
  dry-run    ge --dry-run writes nothing, and names the files that the real
             run writes and deletes, with the edges it writes
  listed     rm --dry-run and rmnf --dry-run list what rm and rmnf delete,
             and these say how many
  repl       the REPL prints and does what ge -e does, also when the
             commands of a line are typed as lines
  mk         after mk p, p holds: mk p again creates nothing, and ls p finds
             a node (if p has no fork). The same for tag
  use        a use: line of an ambiguous mk or tag creates what it stands by
  at         at p cmd does what cmd does at each target of p in turn
  order      the order of conjuncts and of the sides of a union changes
             neither what mk creates or refuses nor what ls finds
  reference  ls finds the targets that the reference evaluator finds
  stores     a line does the same on both kinds of graph, apart from what
             docs/sqlite-graphs.md says and from paths to what only one has
  old        the ge of --old exits, prints and changes the same. A difference
             can be meant, so these are for reading

A run that takes longer than TIMEOUT or more than 1 GB is listed as slow, and
is no finding: nothing bounds what a query costs (docs/commands.md, 5.1).
Known bugs of docs/commands.md, section 8, are allowed for where the code
says "known bug", and counted.
"""
import argparse
import collections
import concurrent.futures
import glob
import itertools
import json
import os
import random
import re
import shutil
import signal
import sqlite3
import subprocess
import sys
import tempfile
import threading

CLI = os.path.dirname(os.path.dirname(os.path.dirname(os.path.abspath(__file__))))
TIMEOUT = 60
OLD = 1000000000  # the modification time of every file before a run
ORIGIN = "0" * 12
MEMBER = "\0."  # the label . of a SQLite graph, which a plain label can spell too
STORES = ["files", "sqlite"]
with open(os.path.dirname(CLI) + "/shared/system-nodes.json") as shared:
    SHARED = json.load(shared)
SYSTEM = {n["name"]: n["id"] for n in SHARED["nodes"]}
# what one kind of graph has below a system node and the other does not, with
# how many steps it goes down
OWN = {"plain-labels": 1, "mime-types": 2, "import-dates": 3, "file-hashes": 1}
KINDS = {"line": 40, "mk": 20, "at": 12, "ls": 20, "garble": 6, "session": 2}


# ---- random graphs

LABELS = {"a": 30, "b": 25, "c": 20, "x": 12, "a b": 5, "": 3}
STRANGE = ['a"b', "a\\b", "é", "a;b", "{", "}", "a/b", "~", "@", "%never",
           "a\nb", " ", "日本", "#t", "it's", "a.b", "-", "."]
BASE62 = "0123456789abcdefghijklmnopqrstuvwxyzABCDEFGHIJKLMNOPQRSTUVWXYZ"


def pick(rng, weights):
    return rng.choices(list(weights), list(weights.values()))[0]


def node_ids(rng, n):
    """The origin, n - 1 other ids, and one that no node has. No two differ
    only in letter case (known bug: those are one file on a Mac)."""
    if rng.random() < 0.7:
        return [str(i).zfill(12) for i in list(range(n)) + [999]]
    ids = {ORIGIN: ORIGIN}
    while len(ids) <= n:
        zero = "0" if rng.random() < 0.15 else ""
        i = (zero + "".join(rng.choices(BASE62, k=12)))[:12]
        ids.setdefault(i.lower(), i)
    return list(ids.values())


def random_graph(rng, size, damaged):
    n = rng.randint(1, 8) if size == "small" else rng.randint(20, 100)
    ids = node_ids(rng, n)
    labels = dict(LABELS)
    if rng.random() < 0.15:
        labels.update(dict.fromkeys(rng.sample(STRANGE, 4), 10))
    elif rng.random() < 0.2:
        labels = {"a": 1, "b": 1}  # many steps with several edges to follow
    edges = []

    def add(a, b):
        edge = [ids[a], pick(rng, labels), ids[b]]
        if edge not in edges:
            edges.append(edge)

    for _ in range(rng.randint(0, 2 * n + 2)):
        a = rng.randrange(n)
        near = n > 10 and rng.random() < 0.7
        add(a, min(n - 1, max(0, a + rng.randint(-3, 3))) if near
            else rng.randrange(n))
    for _ in range(rng.randint(0, 3)):
        add(0, rng.randrange(n))
    tags = rng.sample(["t", "todo"], rng.choice([0, 0, 1, 2]))
    return {
        "ids": ids[:-1], "missing": ids[-1], "edges": edges,
        "labels": list(labels),
        "data": {i: f"data of {i}\n" for i in ids[1:-1] if rng.random() < 0.1},
        "tags": {t: rng.sample(ids[:-1], rng.randint(1, min(3, n)))
                 for t in tags},
        "damage": random_damage(rng, ids, edges) if damaged else None,
    }


def random_damage(rng, ids, edges):
    kind = rng.choice(["no incoming", "no outgoing", "missing", "cut off",
                       "empty", "wrong id", "left over"])
    if kind == "left over" or not edges:
        return ["left over", ids[-1]]
    near = [e for e in edges if ORIGIN in (e[0], e[2])]
    edge = rng.choice(near if near and rng.random() < 0.6 else edges)
    if kind in ("no incoming", "no outgoing"):
        return [kind, edge]
    node = edge[2] if edge[2] != ORIGIN else edge[0]
    return [kind, node] + ([rng.choice(ids)] if kind == "wrong id" else [])


def read_nodes(files):
    """The nodes that the files of a graph hold, by the names of the files,
    and what is wrong with the other files."""
    nodes, problems = {}, []
    for name, (content, _) in files.items():
        if name.endswith(".json"):
            try:
                node = json.loads(content)
                if node["id"] != name[:-5]:
                    raise ValueError(f"it says it is {node['id']}")
                nodes[node["id"]] = node
            except (ValueError, KeyError, TypeError) as e:
                problems.append(f"{name}: {e}")
        elif ".unparsable" in name and name.split(".")[0] + ".json" not in files:
            problems.append(f"{name} is left over")
    return nodes, problems


def write_graph(directory, graph):
    """Add the graph to the node files of a new graph."""
    nodes = {}

    def node(i):
        if i not in nodes:
            path = f"{directory}/{i}.json"
            nodes[i] = {"id": i, "incoming": [], "outgoing": []}
            if os.path.exists(path):
                with open(path) as f:
                    nodes[i] = json.load(f)
        return nodes[i]

    def add(a, label, b):
        node(a)["outgoing"].append({"t": label, "n": b})
        node(b)["incoming"].append({"t": label, "n": a})

    for i in graph["ids"]:
        node(i)
    for edge in graph["edges"]:
        add(*edge)
    tags_node = next(b for _, label, b in edges_of(read_files(directory))
                     if label == "tags")
    for tag, targets in graph["tags"].items():
        tag_id = tag.rjust(12, "9")
        add(tags_node, tag, tag_id)
        for i in targets:
            add(tag_id, "", i)
    texts = {i: json.dumps(v, separators=(",", ":")) for i, v in nodes.items()}
    if graph["damage"]:
        kind, what, *other = graph["damage"]
        if kind in ("no incoming", "no outgoing"):
            a, label, b = what
            i, other_end = (b, a) if kind == "no incoming" else (a, b)
            nodes[i][kind[3:]].remove({"t": label, "n": other_end})
            texts[i] = json.dumps(nodes[i], separators=(",", ":"))
        elif kind == "missing":
            texts.pop(what)
            if what == ORIGIN:  # the file of the new graph
                os.remove(f"{directory}/{ORIGIN}.json")
        elif kind == "cut off":
            texts[what] = texts[what][:len(texts[what]) // 2]
        elif kind == "empty":
            texts[what] = ""
        elif kind == "wrong id":
            new = other[0] if other[0] != what else graph["missing"]
            nodes[what]["id"] = new
            texts[what] = json.dumps(nodes[what], separators=(",", ":"))
        else:
            with open(f"{directory}/{what}.json.unparsable", "w") as f:
                f.write("{}")
    for i, text in texts.items():
        with open(f"{directory}/{i}.json", "w") as f:
            f.write(text)
    for i, text in graph["data"].items():
        with open(f"{directory}/{i}.data", "w") as f:
            f.write(text)


def edges_of(files):
    """The outgoing edges that the node files record, with their numbers."""
    return collections.Counter(
        (i, e["t"], e["n"])
        for i, node in read_nodes(files)[0].items() for e in node["outgoing"])


def damage_in(files):
    nodes, problems = read_nodes(files)
    incoming = collections.Counter(
        (e["n"], e["t"], i) for i, node in nodes.items() for e in node["incoming"])
    outgoing = edges_of(files)
    for edge in sorted(set(incoming) | set(outgoing)):
        if edge[0] not in nodes or edge[2] not in nodes:
            problems.append(f"no node for an end of {edge}")
        elif incoming[edge] != outgoing[edge]:
            problems.append(f"recorded at one end only: {edge}")
    return problems


# The edges that say when a node was made: labels like 12:00:00.5 and 2026
TIME = re.compile(r"\d\d:\d\d:\d\d\.\d+|\d{4}|\d\d")


def created(before, after):
    new = edges_of(after) - edges_of(before)
    return [e for e in new.elements()
            if not TIME.fullmatch(e[1]) and e[0] != SYSTEM["plain-labels"]]


# ---- random paths and commands
#
# A path or command is a list that begins with its kind. Nodes are ids.

REGEXES = ["^a", "b", "^(a|c)$", "x$"]


class Generator:
    def __init__(self, rng, graph):
        self.rng = rng
        self.graph = graph
        # half of the cases use mostly plain steps, so that more is found
        self.plain = rng.random() < 0.5

    def node(self):
        if self.rng.random() < 0.12:
            return self.graph["missing"]
        return self.rng.choice(self.graph["ids"])

    def label(self):
        weights = {l: LABELS.get(l, 15) for l in self.graph["labels"]}
        return pick(self.rng, {**weights, "d": 3})

    def atom(self):
        weights = {"label": 80, "any": 4, "node": 7, "not": 3, "here": 2,
                   "back": 4}
        if not self.plain:
            weights = {"label": 55, "any": 6, "regex": 3, "here": 5, "node": 10,
                       "not": 5, "never": 1.5, "tag": 3, "last": 1,
                       "history": 1, "back": 7, "member": 1.5, "label at": 0.3}
        kind = pick(self.rng, weights)
        if kind == "label":
            return ["label", self.label()]
        if kind == "back":
            return ["~", ["label", self.label()]]
        if kind == "node":
            return ["node", self.node()]
        if kind == "not":
            return ["not", [self.node() for _ in range(self.rng.randint(1, 2))]]
        if kind == "regex":
            return ["regex", self.rng.choice(REGEXES)]
        if kind == "tag":
            return ["tag", self.rng.choice(["t", "todo"])]
        if kind == "history":
            return ["history", self.rng.randint(-1, 3)]
        if kind == "label at":
            return ["label at", self.node()]
        return [kind]

    def path(self, depth):
        rng = self.rng
        if depth <= 0 or rng.random() < 0.3:
            return self.atom()
        weights = {"/": 70, "&": 10, "|": 8, "join": 4, "pin": 8}
        if not self.plain:
            weights = {"/": 38, "&": 18, "|": 18, "~": 4, "targets": 4,
                       "all": 3, "override": 3, "join": 8, "pin": 6}
        kind = pick(rng, weights)
        p = self.path(depth - 1)
        if kind == "/":
            return ["/", p, self.path(depth - 1)]
        if kind in "&|":
            more = [self.path(depth - 1) for _ in range(rng.choice([1, 1, 2]))]
            return [rng.choice(["|", "++", "+"]) if kind == "|" else "&", p, *more]
        if kind == "join":
            return ["/", p, ["here"]]
        if kind == "pin":
            return ["/", p, ["node", self.node()]]
        if kind == "override":
            return [kind, rng.choice(["plus = shared", "plus = relational", ""]), p]
        return [kind, p]

    def relation(self, depth, start):
        """A path for the reference evaluator: every fork is written
        @/(p & q)/@, so that nothing is copied."""
        rng = self.rng
        if depth <= 0 or rng.random() < 0.3:
            kind = pick(rng, {"label": 60, "any": 6, "regex": 4, "here": 4,
                              "member": 2, "node": 10, "not": 5, "never": 1})
            if kind == "label":
                return ["label", self.label()]
            if kind == "node":
                return ["node", self.node()]
            if kind == "not":
                return ["not", [self.node()]]
            return ["regex", rng.choice(REGEXES)] if kind == "regex" else [kind]
        kind = pick(rng, {"/": 50, "&": 20, "|": 22, "~": 15, "targets": 4})
        p = self.relation(depth - 1, start and kind != "&")
        if kind == "/":
            return ["/", p, self.relation(depth - 1, False)]
        if kind == "&":
            more = [self.relation(depth - 1, False) for _ in range(rng.choice([1, 1, 2]))]
            return ["/", ["here"], ["/", ["&", p, *more], ["here"]]]
        if kind == "|":
            return [rng.choice(["|", "++", "+"]), p, self.relation(depth - 1, start)]
        if kind == "targets":
            return ["targets", self.relation(depth - 1, True)]
        # a ~ can make an @N the start of a walk, or a start a test
        return p if mentions(p, {"node", "targets"}) else ["~", p]

    def one_node(self):
        r = self.rng.random()
        if r < 0.4:
            return ["node", self.node()]
        return ["label", self.label()] if r < 0.8 else self.path(1)

    def destination(self):
        rng = self.rng
        label = ["label", rng.choice("zyab")]
        if rng.random() < 0.15:
            label = ["~", label]
        kind = pick(rng, {"label": 50, "under": 35, "to": 12, "odd": 5})
        if kind == "label":
            return label
        if kind == "under":
            return ["/", self.path(1), label]
        if kind == "to":
            return ["/", label, ["node", self.node()]]
        return rng.choice([["any"], ["here"], ["+", label, ["label", "w"]]])

    def command(self, last=False, inner=False):
        """last: nothing follows the command, so that it may be one that
        takes the rest of the line."""
        rng = self.rng
        weights = {
            "ls": 12, "ls all": 1.5, "resolve": 1, "mk": 22, "tag": 6, "rm": 8,
            "rmnf": 5, "mv": 4, "cp": 4, "rn": 5, "cl": 3, "mg": 4,
            "at": 2 if inner else 8, "cd": 5, "dd": 1.5, "nid": 1, "back": 1,
            "cat": 1, "sd": 1.5, "swd": 1.5, "fsck": 0.7, "fix": 0.7}
        if last:
            weights.update({"text": 1.5, "desc": 1.5})
        kind = pick(rng, weights)
        path = self.path(rng.choice([1, 2, 2, 3, 3]))
        if kind in ("mk", "tag"):
            limit = rng.choice([1, 3, 50, "unlimited"]) if rng.random() < 0.08 else None
            return [kind, limit, path] + ([self.one_node()] if kind == "tag" else [])
        if kind in ("rm", "rmnf"):
            return [kind, rng.random() < 0.08, path]
        if kind in ("ls", "cd", "resolve"):
            return [kind, path]
        if kind in ("mv", "cp"):
            return [kind, path, self.one_node()]
        if kind in ("rn", "cl"):
            return [kind, rng.random() < 0.15, path, self.destination()]
        if kind == "mg":
            args = [self.one_node() for _ in range(rng.choice([1, 2, 2, 3]))]
            keep = rng.randrange(len(args)) if rng.random() < 0.3 else None
            return ["mg", keep, *args]
        if kind == "at":
            return self.at(path)
        if kind == "sd":
            return ["sd", None if rng.random() < 0.3 else self.one_node()]
        if kind == "swd":
            return ["swd", self.one_node()]
        if kind == "dd":
            return ["dd", rng.choice("abc")]
        if kind == "back":
            return ["back", rng.randint(0, 2)]
        if kind == "text":
            return ["text", rng.choice(["a", "n"]), rng.choice(["hello", "x; y"])]
        if kind == "desc":
            return ["desc", rng.choice(["hello", "a; b"])]
        return [kind]

    def at(self, path):
        return ["at", path, *(self.command(inner=True)
                              for _ in range(self.rng.choice([1, 1, 2])))]

    def line(self):
        n = self.rng.choice([1, 1, 1, 2, 2, 3])
        return [self.command(last=i == n - 1) for i in range(n)]


def mentions(x, kinds):
    return isinstance(x, list) and (
        bool(x) and isinstance(x[0], str) and x[0] in kinds
        or any(mentions(y, kinds) for y in x))


def quoted(label):
    if re.fullmatch(r"[A-Za-z0-9._'-]+", label) and label != ".":
        return label
    return json.dumps(label, ensure_ascii=False)


def with_member_label(p):
    """The path or command for a SQLite graph, where membership is a label of
    its own. In node files it is the empty label."""
    if p == ["member"]:
        return ["label", MEMBER]
    return [with_member_label(q) for q in p] if isinstance(p, list) else p


def show(p, need=0):
    """The text of a path, in parentheses if it binds looser than need."""
    kind, *args = p
    level = {"|": 1, "++": 1, "+": 1, "&": 2, "/": 3, "~": 4}.get(kind, 5)
    if kind == "label":
        s = "." if args[0] == MEMBER else quoted(args[0])
    elif kind == "node":
        s = "@" + args[0]
    elif kind == "not":
        s = "!{" + ", ".join("@" + i for i in args[0]) + "}"
    elif kind == "regex":
        s = f'regex:"{args[0]}"'
    elif kind == "tag":
        s = "#" + args[0]
    elif kind == "history":
        s = f"%history({args[0]})"
    elif kind == "label at":
        s = "*@" + args[0]
    elif kind in ("targets", "all"):
        s = f"%{kind}({show(args[0])})"
    elif kind == "override":
        s = f"%override({{{args[0]}}}, {show(args[1])})"
    elif kind == "~":
        s = "~" + show(args[0], 5)
    elif kind == "/":
        s = show(args[0], 3) + "/" + show(args[1], 4)
    elif level < 3:
        s = f" {kind} ".join(show(q, level + 1) for q in args)
    else:
        s = {"any": "*", "here": "@", "never": "%never", "last": "%last",
             "member": "."}[kind]
    return f"({s})" if level < need else s


def show_command(c):
    kind, *args = c
    if kind == "ls all":
        return "ls"
    if kind == "at":
        return f"at {show(args[0], 2)} {{{show_line(args[1:])}}}"
    if kind == "mg":
        return "mg" + "".join((" --keep " if i == args[0] else " ") + show(p, 2)
                              for i, p in enumerate(args[1:]))
    if kind == "sd" and args[0] is None:
        return "sd ^deleted"
    option = ""
    if kind in ("mk", "tag", "rm", "rmnf", "rn", "cl"):
        value, *args = args
        if value:
            option = {"mk": f"--max-repairs {value} ", "rm": "--dry-run ",
                      "rn": "--all-parents "}[
                          {"tag": "mk", "rmnf": "rm", "cl": "rn"}.get(kind, kind)]
    texts = [show(a, 2) if isinstance(a, list) else str(a) for a in args]
    return " ".join([kind, option + " ".join(texts)]).rstrip()


def show_line(commands):
    return "; ".join(map(show_command, commands))


def permuted(rng, p):
    """The path with its conjuncts and the sides of its unions reordered."""
    if not isinstance(p, list):
        return p
    kind, *args = p
    if kind == "not":
        return p
    args = [permuted(rng, a) for a in args]
    if kind in ("&", "|", "++", "+"):
        rng.shuffle(args)
    return [kind, *args]


def garbled(rng, text):
    chars = list(text)
    for _ in range(rng.randint(1, 3)):
        i = rng.randrange(len(chars))
        change = rng.choice(["drop", "double", "insert", "insert", "swap"])
        if change == "drop" and len(chars) > 1:
            del chars[i]
        elif change == "double":
            chars.insert(i, chars[i])
        elif change == "swap":
            chars[i - 1], chars[i] = chars[i], chars[i - 1]
        else:
            chars.insert(i, rng.choice("()&|/+~@!{}%#*\"'; ,^.ab0\\\t"))
    return "".join(chars)


# ---- the reference evaluator


def relation(p, nodes, edges, start=True):
    """The pairs of nodes that p leads from and to, for a path in which
    nothing is copied (Generator.relation). start: p starts a walk, where an
    @N is the node to start at; elsewhere it is a test."""
    kind, *args = p
    if kind == "label":
        return {(a, b) for a, l, b in edges if l == args[0]}
    if kind == "member":
        return {(a, b) for a, l, b in edges if l == ""}
    if kind == "any":
        return {(a, b) for a, _, b in edges}
    if kind == "regex":
        return {(a, b) for a, l, b in edges if re.search(args[0], l)}
    if kind == "here":
        return {(n, n) for n in nodes}
    if kind == "not":
        return {(n, n) for n in nodes if n not in args[0]}
    if kind in ("node", "targets"):
        found = ({args[0]} & set(nodes) if kind == "node" else
                 {b for a, b in relation(args[0], nodes, edges) if a == ORIGIN})
        return {(n if start else m, m) for m in found for n in nodes}
    if kind == "never":
        return set()
    if kind == "~":
        return {(b, a) for a, b in relation(args[0], nodes, edges, start)}
    if kind == "/":
        after = collections.defaultdict(set)
        for b, c in relation(args[1], nodes, edges, False):
            after[b].add(c)
        return {(a, c) for a, b in relation(args[0], nodes, edges, start)
                for c in after[b]}
    sides = [relation(q, nodes, edges, start) for q in args]
    return set.intersection(*sides) if kind == "&" else set.union(*sides)


# ---- running ge


class Slow(Exception):
    pass


class Stopped(Exception):
    pass


Run = collections.namedtuple("Run", "typed code out err directory files")
running = set()  # the processes of ge, to end them when we are ended
stopping = threading.Event()


class Ge:
    """Runs ge for a case on fresh copies of graphs, in the temporary
    directory tmp."""

    def __init__(self, binary, tmp, template, case=None, old=None):
        self.binary, self.tmp, self.template = binary, tmp, template
        self.case, self.old = case, old
        self.names = (f"{tmp}/{i}" for i in itertools.count())

    def start(self, directory, arguments, stdin=None):
        if stopping.is_set():
            raise Stopped()
        # GHCRTS: the most memory that ge may use
        env = dict(os.environ, XDG_DATA_HOME=self.tmp + "/xdg", EDITOR="true",
                   GHCRTS="-M1g")
        env.pop("VISUAL", None)
        process = subprocess.Popen(
            [self.binary, "--test-only-monotonic-increasing-deterministic-time",
             *arguments, directory],
            stdin=subprocess.PIPE, stdout=subprocess.PIPE,
            stderr=subprocess.PIPE, env=env)
        running.add(process)
        try:
            out, err = process.communicate((stdin or "").encode(), TIMEOUT)
        except subprocess.TimeoutExpired:
            process.kill()
            process.communicate()
            raise Slow(f"more than {TIMEOUT} s") from None
        finally:
            running.discard(process)
        return process.returncode, out.decode(errors="replace"), err.decode(errors="replace")

    def new_graph(self, graph):
        """The directory of a graph of the kind of the case, or None if ge
        does not import it."""
        directory = next(self.names)
        shutil.copytree(self.template, directory)
        write_graph(directory, graph)
        if self.case.store == "files":
            return directory
        database, code, out, err = self.start_again(
            lambda target: None,
            ["--test-only-nid-generation-seed", "0",
             "--import-node-files", directory, "-e", "nid"])
        self.case.check("import", [f"exit code {code}: {err}"] if code else [])
        return None if code else database

    def start_again(self, prepare, arguments, stdin=None):
        """Start ge on a new directory, which prepare fills, until it is not
        killed from outside (SIGKILL), as some runs are on a loaded machine. No
        other signal is let pass: a crash of ge can be one run in thousands."""
        for _ in range(4):
            directory = next(self.names)
            prepare(directory)
            code, out, err = self.start(directory, arguments, stdin)
            if code == 251:
                raise Slow("more than 1 GB")
            if code != -9:
                return directory, code, out, err
            self.case.checks["runs killed from outside and made again"] += 1
        raise Slow("killed from outside four times")

    def run(self, source, seed, line=None, stdin=None, dry=False):
        """Run a line (ge -e) or the REPL on a copy of the graph in source."""
        arguments = ["--test-only-nid-generation-seed", str(seed)]
        arguments += ["--dry-run"] if dry else []
        arguments += ["-e", line] if line is not None else []

        def copy(directory):
            shutil.copytree(source, directory)
            for name in os.listdir(directory):
                os.utime(f"{directory}/{name}", (OLD, OLD))

        directory, code, out, err = self.start_again(copy, arguments, stdin)
        # the last column of a listing: SQLite graphs have real times
        out = re.sub(r"\x1b\[0;33m.*", "", out)
        if line is None:
            out = re.sub(r"\n?Goodbye!\n*$", "", out.replace("g> ", ""))
        else:
            err = re.sub(r"^option -e: ", "", re.sub(r"\n*Usage: ge.*", "", err, flags=re.S))

        def clean(text):
            text = re.sub(r"\x1b\[[0-9;]*m", "", text.replace(directory, "GRAPH"))
            return "\n".join(l for l in text.split("\n") if l.strip())

        run = Run(stdin if line is None else line, code, clean(out), clean(err),
                  directory, read_files(directory))
        problems = [f"exit code {code}"] if code not in (0, 1) else []
        problems += {m[0] for m in INTERNAL.finditer(run.out + "\n" + run.err)}
        self.case.check("runs", problems, run)
        return run


def read_files(directory):
    """The content and the modification time of every file."""
    if os.path.exists(directory + "/graph.sqlite3"):
        return read_database(directory + "/graph.sqlite3")
    files = {}
    for name in os.listdir(directory):
        path = f"{directory}/{name}"
        with open(path, "rb") as f:
            files[name] = f.read(), os.stat(path).st_mtime
    return files


def read_database(path):
    """The node files that would hold what a database does, with the number of
    changes in its log as their time."""
    db = sqlite3.connect(path)
    edges = db.execute("SELECT DISTINCT s, l, o FROM edge ORDER BY s, l, o").fetchall()
    # a merged node is only the edge that says where it went
    nodes = {n: {"id": n, "incoming": [], "outgoing": []} for n, in db.execute(
        "SELECT ? UNION SELECT n FROM node UNION SELECT s FROM edge WHERE l = ?",
        (ORIGIN, SYSTEM["merged-into"]))}
    data = {n: inline if inline is not None else digest for n, digest, inline
            in db.execute("SELECT n, hash, inline FROM data WHERE hash IS NOT NULL")}
    [time] = db.execute("SELECT count(*) FROM change").fetchone()
    db.close()
    plain = {o for s, _, o in edges if s == SYSTEM["plain-labels"]}
    system = {o: l for s, l, o in edges if s == SYSTEM["system-edges"]}

    def text(label):
        if label == SYSTEM["."]:
            return MEMBER
        name = system.get(label, label)
        return data[name].decode() if name in plain else "*@" + label  # as in a path

    for s, l, o in edges:
        # a node that is not there is damage, which the other end shows
        if s in nodes:
            nodes[s]["outgoing"].append({"t": text(l), "n": o})
        if o in nodes:
            nodes[o]["incoming"].append({"t": text(l), "n": s})
    return {**{n + ".json": (json.dumps(v).encode(), time) for n, v in nodes.items()},
            **{n + ".data": (content, time) for n, content in data.items()},
            "log": (str(time).encode(), time)}


def changes(before, after):
    """The names of the files whose content differs."""
    return sorted(name for name in before.keys() | after.keys()
                  if before.get(name, (None,))[0] != after.get(name, (None,))[0])


# ---- reading what ge prints

INTERNAL = re.compile(
    r"failed unexpectedly|CallStack \(from|error, called at|Prelude\.|"
    r"\b\w*Exception\b|Non-exhaustive|Irrefutable|<<loop>>|user error \(|"
    r"internal error|fromJust|head: empty|empty list|index too large|"
    r"withBinaryFile|openFile|does not exist \(No such|resource busy|"
    r"Map\.!|^ge: ", re.M | re.I)
STRING = r'"(?:[^"\\]|\\.)*"'
NODE = r"(?:@\w+|new\d+)"
EDGE = re.compile(rf"({NODE}) -({STRING}|\*(?:@\w+)?)-> ({NODE})")
CODE = re.compile(r"\(([A-Z][A-Za-z]+)\)")
SHAPES = {"ExpansionTooLarge", "ReturnsToMeetingPoint", "WildcardJoin",
          "SeveralWildcards", "CircularSuppliers"}
READS = {"ls", "ls all", "resolve", "cd", "nid", "back", "cat", "fsck"}
ESCAPES = {"n": "\n", "t": "\t", "r": "\r", "a": "\a", "b": "\b", "f": "\f",
           "v": "\v", "&": ""}


def unquoted(literal):
    """The text of a Haskell string literal, as show writes our labels."""
    return re.sub(r"\\(\d+|.)", lambda m: chr(int(m[1])) if m[1].isdigit()
                  else ESCAPES.get(m[1], m[1]), literal[1:-1])


def listed_edges(text):
    """The edges in text, with None for a label *."""
    def label(text):
        return unquoted(text) if text[0] == '"' else None if text == "*" else text

    return as_printed((a.removeprefix("@"), label(l), b.removeprefix("@"))
                      for a, l, b in EDGE.findall(text))


def as_printed(edges):
    """The edges with membership as ge prints it, which is as a label "."."""
    return [(a, "." if l == MEMBER else l, b) for a, l, b in edges]


def listed_nodes(text):
    """The nodes that ls lists."""
    lines = [l for l in text.split("\n") if not l.startswith("nonexistent nodes")]
    return set(re.findall(r"@(\w{12})\b", re.sub(STRING, "", "\n".join(lines))))


def same_edges(wanted, edges, fixed):
    """Whether the edges are the wanted ones, up to the ids of the nodes
    that are not in fixed."""
    wanted, edges = as_printed(wanted), as_printed(edges)
    if len(wanted) != len(edges):
        return False

    def go(i, names):
        if i == len(wanted):
            return True
        a, label, b = wanted[i]
        for j, (c, l, d) in enumerate(edges):
            if j in used or label not in (None, l):
                continue
            new = dict(names)
            if all((x == y if x in fixed or y in fixed else
                    new.setdefault(x, y) == y) for x, y in ((a, c), (b, d))) \
                    and len(set(new.values())) == len(new):
                used.add(j)
                if go(i + 1, new):
                    return True
                used.remove(j)
        return False

    used = set()
    return go(0, {})


# ---- one case


class Case:
    def __init__(self, index, options, store):
        self.index, self.store = index, store
        rng = random.Random(f"{options.seed}-{options.kind}-{options.size}-{index}")
        self.kind = options.kind or pick(rng, KINDS)
        size = options.size
        if size == "mix":
            size = pick(rng, {"small": 80, "medium": 20})
        damaged = self.kind != "ls" and rng.random() < 0.12
        self.graph = random_graph(rng, size, damaged)
        if store == "sqlite":
            self.graph["damage"] = None
        g = Generator(rng, self.graph)
        depth = rng.choice([1, 2, 3, 3])
        self.commands = None  # of a garbled line there are none
        if self.kind == "mk":
            self.commands = [["mk", None, g.path(depth)] if rng.random() < 0.85
                             else ["tag", None, g.path(depth), g.one_node()]]
        elif self.kind == "at":
            self.commands = [g.at(g.path(rng.choice([1, 2, 2])))]
        elif self.kind == "ls":
            self.commands = [["ls", g.relation(rng.choice([2, 3, 3, 4]), True)]]
        elif self.kind == "session":
            self.commands = [c for _ in range(rng.randint(8, 25)) for c in g.line()]
        else:
            self.commands = g.line()
        if store == "sqlite":
            self.commands = with_member_label(self.commands)
        self.line = show_line(self.commands)
        if self.kind == "session":
            self.line = "\n".join(map(show_command, self.commands))
        elif self.kind == "garble":
            self.line = garbled(rng, self.line)
            self.commands = None
        self.seed = rng.randrange(10 ** 6)
        self.checks = collections.Counter()
        self.findings = []
        self.slow = None
        self.before = None  # the files of its graph
        self.first = None  # the first run

    def check(self, name, problems, *runs):
        self.checks[f"{self.store}: {name}"] += 1
        if problems:
            self.findings.append({
                "check": name, "store": self.store, "problem": "; ".join(problems),
                "runs": [r._replace(files=None)._asdict() for r in runs]})

    def known(self, bug):
        self.checks[f"{self.store}: known bug: {bug}"] += 1

    # what we print of ids: the number of the node in the graph
    def short(self, text):
        for n, i in enumerate(self.graph["ids"] + [self.graph["missing"]]):
            text = text.replace(i, str(n if i != self.graph["missing"] else 999))
        return text

    def shown(self):
        graph, short = self.graph, self.short
        ends = {i for a, _, b in graph["edges"] for i in (a, b)}
        items = [f"{a} -{quoted(l)}-> {b}" for a, l, b in graph["edges"]]
        items += [i for i in graph["ids"] if i not in ends]
        text = f"  graph: {short(', '.join(items))}\n"
        for extra in ("data", "tags", "damage"):
            if graph[extra]:
                value = list(graph["data"]) if extra == "data" else graph[extra]
                text += f"  {extra}: {short(json.dumps(value, ensure_ascii=False))}\n"
        return text + f"  line: {short(self.line)}\n"


def run_case(case, ge):
    """Run the checks of a case. What they find is in the case."""
    try:
        source = ge.new_graph(case.graph)
        if source is None:
            return
        before = case.before = read_files(source)
        if case.kind == "session":
            return check_session(case, ge, source, before)
        run = case.first = ge.run(source, case.seed, case.line)
        check_old(case, ge, source, line=case.line)
        check_whole(case, ge, before, run)
        commands = case.commands
        check_repl(case, ge, source, run)
        check_dry_run(case, ge, source, before, run)
        if commands is None:
            if "<interactive>:" in run.err:
                case.check("unchanged", changes(before, run.files), run)
            return
        # fix changes what the checks below go by, and neither it nor fsck
        # stops a line when it fails
        if mentions(commands, {"fix", "fsck"}):
            return
        check_unchanged(case, ge, source, before, run)
        if len(commands) > 1:
            return
        [command] = commands
        kind = command[0]
        if case.graph["damage"]:
            return
        if kind in ("rm", "rmnf") and run.code == 0 and not command[1]:
            check_listed(case, ge, source, before, run)
        if kind in ("mk", "tag") and run.code == 0:
            check_made(case, ge, run)
        if kind in ("mk", "tag", "at") and "had already run" not in run.err:
            check_use(case, ge, source, before, run)
        if kind == "at" and run.code == 0:
            check_at(case, ge, source, run)
        if kind in ("mk", "ls"):
            check_order(case, ge, source, before, run)
        if case.kind == "ls":
            edges = list(edges_of(before))
            found = {b for a, b in relation(command[1], read_nodes(before)[0], edges)
                     if a == ORIGIN}
            listed = listed_nodes(run.out)
            case.check("reference", [
                f"ls lists {sorted(listed)}, the reference finds {sorted(found)}"]
                if run.code != 0 or listed != found else [], run)
    except Slow as e:
        case.slow = str(e)


def check_whole(case, ge, before, run):
    damage = damage_in(run.files)
    if not case.graph["damage"]:
        fsck = ge.run(run.directory, case.seed, "fsck")
        if fsck.code != 0:
            damage.append("fsck reports damage")
        case.check("whole", damage, run, fsck)
        return
    # Accepted (docs/damaged-graphs.md, "What this does not catch", 1): a
    # node is deleted while a file that was not read has a lone record of it
    old = damage_in(before)
    accepted = {d.replace("recorded at one end only:", "no node for an end of")
                for d in old}
    case.check("whole", [f"new damage: {d}" for d in damage
                         if d not in old and d not in accepted], run)
    fix = ge.run(run.directory, case.seed, "fix")
    fsck = ge.run(fix.directory, case.seed, "fsck")
    left = damage_in(fix.files) + (["fsck reports damage"] if fsck.code else [])
    case.check("fix", [] if "not repaired" in fix.out + fix.err else left,
               run, fix, fsck)


def check_session(case, ge, source, before):
    typed = case.line + "\n"
    run = case.first = ge.run(source, case.seed, stdin=typed)
    check_old(case, ge, source, stdin=typed)
    dry = ge.run(source, case.seed, stdin=typed, dry=True)
    check_whole(case, ge, before, run)
    case.check("dry-run", written(before, dry), dry)


def differences(before, run, other_before, other):
    """How two runs differ, which can be on graphs of different kinds, up to
    the ids of new nodes."""
    fixed = set(read_nodes(before)[0]) & set(read_nodes(other_before)[0])

    def comparable(text):
        text = re.sub(r"@(\w{12})\b", lambda m: m[0] if m[1] in fixed else "@new", text)
        # nodes are listed by their ids
        return sorted(l for l in text.split("\n") if l)

    def data(files, new):
        found = {n[:-5]: c for n, (c, _) in files.items() if n.endswith(".data")}
        return sorted(c if new else (i, c) for i, c in found.items() if new != (i in fixed))

    old, new = edges_of(before), edges_of(run.files)
    other_old, other_new = edges_of(other_before), edges_of(other.files)
    nodes, other_nodes = (read_nodes(r.files)[0].keys() for r in (run, other))
    ways = {
        "exit code": run.code == other.code,
        "output": comparable(run.out) == comparable(other.out),
        "errors": comparable(run.err) == comparable(other.err),
        "deleted edges": old - new == other_old - other_new,
        "new edges": same_edges(list((new - old).elements()),
                                list((other_new - other_old).elements()), fixed),
        "nodes": nodes & fixed == other_nodes & fixed and len(nodes) == len(other_nodes),
        "data": all(data(run.files, n) == data(other.files, n) for n in (False, True)),
    }
    return [f"other {what}" for what, same in ways.items() if not same]


def check_old(case, ge, source, **typed):
    if ge.old:
        old = ge.old.run(source, case.seed, **typed)
        case.check("old", differences(case.before, case.first, case.before, old), case.first, old)


def shared_part(files):
    """The files without what only one kind of graph has, and with membership
    as node files write it."""
    edges, own = edges_of(files), set(SYSTEM.values()) - {ORIGIN}
    own |= {n["description"]["id"] for n in SHARED["nodes"] if "description" in n}
    for name, depth in OWN.items():
        below = {SYSTEM[name]}
        for _ in range(depth):
            below = {b for a, _, b in edges if a in below}
            own |= below
    nodes = {n: {"id": n, **{way: [{"t": "" if e["t"] == MEMBER else e["t"], "n": e["n"]}
                                   for e in node[way] if e["n"] not in own]
                             for way in ("incoming", "outgoing")}}
             for n, node in read_nodes(files)[0].items() if n not in own}
    return {**{n + ".json": (json.dumps(v), 0) for n, v in nodes.items()},
            **{n: f for n, f in files.items() if n.endswith(".data") and n[:-5] not in own}}


def check_stores(files, sqlite):
    """Compare the first runs of a case on both kinds of graph."""
    if not files.first or not sqlite.first or files.graph["damage"]:
        return
    # mg keeps another node, and fsck and fix are about the files
    if mentions(files.commands, {"mg", "fsck", "fix"}):
        return
    # an import keeps the empty label, which is no membership then
    if mentions(files.commands, {"member", "tag"}) and '""' in files.line + files.shown():
        return
    # the system nodes and their edges are not the same, the origin has no data
    # in a SQLite graph, and node files have no label *@N
    printed = files.first.out + files.first.err + sqlite.first.out + sqlite.first.err
    if re.search(r"\((system-node-data|no-semantic-labels-in-node-files)\)", printed) or any(
            n in printed for n in SYSTEM.values() if n != ORIGIN):
        return

    def part(case):
        run = case.first
        # in node files any edge from a tag gives the tag, and the date of a
        # node is an edge to it, which rmnf counts
        out = re.sub(r"^created \d+ plain labels?$|( #\S+)+ *$", "", run.out, flags=re.M)
        out = re.sub(r"^(deleted \d+ nodes?) and .*", r"\1", out, flags=re.M)
        # the order of the ways of an mk differs, and check_use tries them
        err = re.sub(r"^ +(\d+\.|creates:|use:) .*\n?", "", run.err, flags=re.M)
        # the routes of a %all name its labels by their nodes too
        out, err = (re.sub(r'"\.?"', ".", re.sub(r'(?<=[\w"])@\w{12}\b', "", text))
                    for text in (out, err))
        return shared_part(case.before), run._replace(
            out=out, err=err, files=shared_part(run.files))

    sqlite.check("stores", differences(*part(files), *part(sqlite)), files.first, sqlite.first)


def written(before, run):
    return sorted({name for name, (_, time) in run.files.items()
                   if time not in (OLD, before.get(name, (None, None))[1])}
                  | (before.keys() - run.files.keys()))


def check_repl(case, ge, source, run):
    ways = [("the line in the REPL", case.line)]
    if case.commands and len(case.commands) > 1 and run.code == 0:
        ways.append(("its commands as lines", "\n".join(map(show_command, case.commands))))
    for way, typed in ways:
        repl = ge.run(source, case.seed, stdin=typed + "\n")

        def errors(r):
            # which damage is warned of can differ: the REPL reads the
            # system nodes before the first command
            return {l for l in r.err.split("\n") if not case.graph["damage"]
                    or not l.startswith(("warning: the graph is damaged", "- ", "fsck lists"))}

        problems = [f"{way}: exit code {repl.code}"] if repl.code else []
        if "<interactive>:" in run.err and not run.out:
            # the REPL prints parse errors on stdout
            if run.err not in (repl.out, repl.err):
                problems.append(f"{way}: another parse error")
        else:
            if run.out != repl.out:
                problems.append(f"{way}: another output")
            if errors(run) != errors(repl):
                problems.append(f"{way}: other errors")
        if changes(run.files, repl.files):
            problems.append(f"{way}: other files: {changes(run.files, repl.files)}")
        case.check("repl", problems, run, repl)


def dry_run_of_database(before, run, dry):
    """What is wrong with the actions that a dry run on a SQLite graph lists,
    and its other lines."""
    def state(files):
        sizes = {n[:-5]: len(c) for n, (c, _) in files.items() if n.endswith(".data")}
        return {"node": set(read_nodes(files)[0]), "edge": set(as_printed(edges_of(files))),
                "data": set(sizes.items())}

    def without_merged(facts):
        merged = {a for a, label, _ in facts["edge"] if label == "merged-into"}
        return {**facts, "node": facts["node"] - merged}

    would, other = state(before), []
    for line in dry.out.split("\n"):
        fact = re.match(r"would (add|remove) the (node|edge) (.*)", line)
        data = re.match(r"would (?:set|delete) the data of @(\w+)(?: \((\d+) bytes\))?", line)
        if fact:
            way, kind, what = fact.groups()
            what = {what[1:]} if kind == "node" else set(listed_edges(what))
            would[kind] = would[kind] | what if way == "add" else would[kind] - what
        elif data:
            would["data"] = {d for d in would["data"] if d[0] != data[1]}
            would["data"] |= {(data[1], int(data[2]))} if data[2] else set()
        else:
            other.append(line)
    would, really = without_merged(would), without_merged(state(run.files))
    return [f"it says {sorted(would[k] - really[k])} and not {sorted(really[k] - would[k])}"
            for k in would if would[k] != really[k]], other


def check_dry_run(case, ge, source, before, run):
    dry = ge.run(source, case.seed, case.line, dry=True)
    problems = [f"it wrote {name}" for name in written(before, dry)]
    commands = case.commands
    # a later step of a line or an at does not see what an earlier one
    # would have written
    single = commands and len(commands) == 1 and commands[0][0] not in ("at", "fix")
    if single and case.store == "sqlite":
        wrong, other = dry_run_of_database(before, run, dry)
        problems += wrong
    elif single:
        writes, deletes, other = {}, set(), []
        for line in dry.out.split("\n"):
            node = re.match(r'would write: @\w+\{out=\[(.*)\]\} -> "GRAPH/(.*)"$', line)
            path = re.match(r'would delete at path: "GRAPH/(.*)"$', line)
            data = re.match(r'(delete|overwrite \d+ bytes of) data for @(\w+)\."\.?data"$', line)
            if node:
                # known bug: ids without their leading zeros
                writes[node[2]] = sorted(
                    (unquoted(l), n.zfill(12)) for n, l in
                    re.findall(rf"@(\w+) via ({STRING})", node[1]))
            elif path:
                deletes.add(path[1])
            elif data:
                name = data[2].zfill(12) + ".data"
                if data[1] != "delete":
                    writes[name] = None
                elif name in before:
                    deletes.add(name)
                else:
                    case.known("a dry run deletes data that is not there")
            else:
                other.append(line)
        really = set(written(before, run))
        deleted = before.keys() - run.files.keys()
        if set(writes) != really - deleted:
            problems.append(f"it names {sorted(writes)}, written were {sorted(really - deleted)}")
        if deletes != deleted:
            problems.append(f"it deletes {sorted(deletes)}, deleted were {sorted(deleted)}")
        nodes = read_nodes(run.files)[0]
        for name, edges in writes.items():
            node = nodes.get(name[:-5])
            if edges is not None and node and edges != sorted(
                    (e["t"], e["n"]) for e in node["outgoing"]):
                problems.append(f"it gives {name} other edges")
    if single:
        other = [re.sub(r"^would (create|delete)(?= \d)", r"\1d", l) for l in other]
        if (dry.code, "\n".join(other), dry.err) != (run.code, run.out, run.err):
            problems.append("another exit code, output or error")
    case.check("dry-run", problems, run, dry)


def targets_of(ge, source, seed, before_at, path):
    """The nodes at which an at after these commands runs its command, and
    None if it fails before."""
    first = ge.run(source, seed, show_line(before_at)) if before_at else None
    run = ge.run(source, seed, show_line([*before_at, ["at", path, ["nid"]]]))
    if run.code != 0:
        return None
    lines = run.out.split("\n") if run.out else []
    return [l[1:] for l in lines[len(first.out.split("\n")) if first and first.out else 0:]]


def check_unchanged(case, ge, source, before, run):
    commands = case.commands
    reads = all(c[0] in READS or c[0] in ("rm", "rmnf") and c[1] for c in commands)
    if run.code == 0:
        if reads or len(commands) == 1 and commands[0][0] != "at" \
                and "nothing was changed" in run.err:
            case.check("unchanged", changes(before, run.files), run)
        return
    if run.code != 1:
        return
    if case.graph["damage"] and mentions(commands, {"at"}):
        # an at next to damage decides for all of its targets at once
        if "had already run" not in run.err:
            case.check("unchanged", changes(before, run.files), run)
        return

    def fails(line):
        return ge.run(source, case.seed, show_line(line)).code == 1

    n = next(n for n in range(1, len(commands) + 1)
             if n == len(commands) or fails(commands[:n]))
    stays, failed = commands[:n - 1], commands[n - 1]
    if failed[0] == "at":
        targets = targets_of(ge, source, case.seed, stays, failed[1])
        for i, target in enumerate(targets or []):
            here = [["at", ["node", target], *failed[2:k]]
                    for k in range(3, len(failed) + 1)]
            k = next((k for k, c in enumerate(here) if fails([*stays, c])), None)
            if k is None:
                stays = [*stays, here[-1]]
                continue
            if failed[2 + k][0] == "at":
                return  # an at in an at: what of it stays is not worked out
            stays = [*stays, here[k - 1]] if k else stays
            break
        else:
            if targets:
                if any(t + ".json" not in run.files for t in targets):
                    case.known("at runs at a target that is gone")
                else:
                    case.check("unchanged", ["at failed, and does not at its targets one by one"], run)
                return
    if not stays:
        case.check("unchanged", changes(before, run.files), run)
        return
    expected = ge.run(source, case.seed, show_line(stays))
    different = changes(expected.files, run.files)
    case.check("unchanged", [f"other files than after {show_line(stays)!r} "
                             f"(exit code {expected.code}): {different}"]
               if different else [], run, expected)


def check_listed(case, ge, source, before, run):
    kind, _, path = case.commands[0]
    lists = ge.run(source, case.seed, show_line([[kind, True, path]]))
    # these write a label as it is, without escapes
    edges = sorted(re.findall(r"^would delete edge (.*?-> @\w{12})$", lists.out, re.M | re.S))
    deleted = sorted(f'@{a} -"{label}"-> @{b}' for a, label, b in as_printed(
        edges_of(before) - edges_of(run.files)))
    problems = []
    if edges != deleted:
        problems.append(f"it lists {edges}, deleted were {deleted}")
    nodes = set(re.findall(r"would delete node @(\w+)", lists.out))
    gone = {n[:-5] for n in before.keys() - run.files.keys() if n.endswith(".json")}
    if nodes != gone:
        problems.append(f"it lists {sorted(nodes)}, deleted were {sorted(gone)}")
    counts = [(len(nodes), "node")] if kind == "rmnf" else []
    counts.append((len(edges), "edge"))
    wanted = "deleted " + " and ".join(
        f"{n} {what}{'' if n == 1 else 's'}" for n, what in counts)
    said = [l for l in run.out.split("\n") if l.startswith("deleted ")]
    if said != [wanted] * any(n for n, _ in counts):
        problems.append(f"it says {said}, not {wanted!r}")
    case.check("listed", problems + written(before, lists), run, lists)


def check_made(case, ge, run):
    kind, _, path, *target = case.commands[0]
    # what these find can be more once the path is made
    if mentions(path, {"targets", "all"}) or target and target[0][0] != "node":
        return
    again = ge.run(run.directory, case.seed + 1, case.line)
    problems = [f"again, it changed {name}" for name in changes(run.files, again.files)]
    if again.code != 0 or kind == "mk" and "created 0 new nodes and 0 new edges" not in again.out:
        problems.append("again, it did not find the path")
    runs = [run, again]
    if not mentions(path, {"&"}):
        end = [["/", path, ["member"]]] if target else [path]
        runs.append(ge.run(run.directory, case.seed + 1, show_line([["ls", *end]])))
        if runs[-1].code != 0 or not listed_nodes(runs[-1].out):
            problems.append("ls does not find the path")
    case.check("mk", problems, *runs)


def check_use(case, ge, source, before, run):
    ways = re.findall(r"^ *creates: (.*)\n *use: (.*)$", run.err, re.M)
    for creates, use in ways:
        used = ge.run(source, case.seed + 1, use)
        wanted, edges = listed_edges(creates), created(before, used.files)
        good = used.code == 0 and same_edges(wanted, edges, set(read_nodes(before)[0]))
        case.check("use", [] if good else [f"{use!r} created {edges}, not {creates}"], run, used)


def check_at(case, ge, source, run):
    _, path, *body = case.commands[0]
    # a cd or mg moves, and the history is that of the whole line
    if mentions(body, {"cd", "back", "history", "last", "mg"}):
        return
    targets = targets_of(ge, source, case.seed, [], path)
    if not targets:
        case.check("at", changes(read_files(source), run.files) + run.out.split(), run)
        return
    if any(t + ".json" not in run.files for t in targets):
        case.known("at runs at a target that is gone")
        return
    apart = ge.run(source, case.seed, show_line([["at", ["node", t], *body] for t in targets]))
    problems = changes(run.files, apart.files)
    if (run.code, run.out, set(run.err.split("\n"))) != (apart.code, apart.out, set(apart.err.split("\n"))):
        problems.append("another output")
    case.check("at", problems, run, apart)


def check_order(case, ge, source, before, run):
    *command, path = case.commands[0]
    other_path = permuted(random.Random(case.seed), path)
    if other_path == path:
        return
    other = ge.run(source, case.seed, show_line([[*command, other_path]]))

    def refusal(r):
        # of several shapes that mk refuses, it names one of the first side
        codes = {"a shape" if c in SHAPES else c for c in CODE.findall(r.err)}
        return r.code, codes, re.findall(r"in (\d+) ways", r.err)

    problems = [f"{refusal(run)}, reordered {refusal(other)}"] if refusal(run) != refusal(other) else []
    if command[0] == "ls" and listed_nodes(run.out) != listed_nodes(other.out):
        problems.append("other targets")
    if not same_edges(created(before, run.files), created(before, other.files),
                      set(read_nodes(before)[0])):
        problems.append("other edges created")
    case.check("order", [f"{p}: {show(other_path)}" for p in problems], run, other)


# ---- all cases


def default_bin():
    found = glob.glob(CLI + "/.stack-work/install/*/*/*/bin/ge")
    if not found:
        sys.exit("no ge in cli/.stack-work: build it, or give --bin")
    return max(found, key=os.path.getmtime)


def run_index(index, options, ge):
    """The case on each kind of graph."""
    cases = [Case(index, options, store) for store in options.stores]
    for case in cases:
        with tempfile.TemporaryDirectory(dir=ge.tmp) as tmp:
            old = ge.old and Ge(ge.old, tmp + "/old", None, case)
            run_case(case, Ge(ge.binary, tmp, ge.template, case, old))
    if len(cases) == 2:
        check_stores(*cases)
    return cases


def report(case, options, findings_file):
    again = f"--case {case.index} --seed {options.seed} --size {options.size}"
    again += f" --store {options.store}" + (f" --old {options.old}" if options.old else "")
    again += f" --kind {options.kind}" if options.kind else ""
    if case.slow:
        print(f"slow on {case.store} ({case.slow}): {again}\n{case.shown()}")
    for finding in case.findings:
        print(f"{finding['check']} ({case.store}): {case.short(finding['problem'])[:600]}\n"
              f"  again: {again}\n{case.shown()}", flush=True)
        findings_file.write(json.dumps({"again": again, **finding, "line": case.line,
                                        "graph": case.graph}, ensure_ascii=False) + "\n")
    findings_file.flush()


def main():
    parser = argparse.ArgumentParser(
        usage=__doc__.split("usage: ")[1].split("\n\n")[0],
        description=__doc__.split("\n\n", 2)[2],
        formatter_class=argparse.RawDescriptionHelpFormatter)
    parser.add_argument("--count", type=int, default=500)
    parser.add_argument("--start", type=int, default=0)
    parser.add_argument("--case", type=int)
    parser.add_argument("--seed", default="0")
    parser.add_argument("--kind", choices=KINDS)
    parser.add_argument("--size", choices=["small", "medium", "mix"], default="small")
    parser.add_argument("--store", choices=[*STORES, "both"], default="both")
    parser.add_argument("--old")
    parser.add_argument("--jobs", type=int, default=4)
    parser.add_argument("--bin")
    parser.add_argument("--out")
    options = parser.parse_args()
    options.stores = STORES if options.store == "both" else [options.store]
    indices = range(options.start, options.start + options.count)
    if options.case is not None:
        indices = [options.case]
    out = options.out or tempfile.mkdtemp(prefix="ge-fuzz-")
    os.makedirs(out, exist_ok=True)
    checks, cases, bad, slow = collections.Counter(), 0, 0, 0
    with tempfile.TemporaryDirectory(prefix="ge-fuzz-") as tmp, \
            open(f"{out}/findings.jsonl", "w") as findings_file, \
            concurrent.futures.ThreadPoolExecutor(options.jobs) as pool:
        tmp = os.path.realpath(tmp)
        # a copy, since a build may replace the installed one meanwhile
        binary = shutil.copy(options.bin or default_bin(), tmp + "/ge")
        old = options.old and shutil.copy(options.old, tmp + "/ge-old")
        ge = Ge(binary, tmp, tmp + "/template", old=old)
        code, _, err = ge.start(ge.template, ["--new", "-e", "nid"])
        if code != 0:
            sys.exit(f"ge made no new graph (exit code {code}): {err}")
        futures = [pool.submit(run_index, i, options, ge) for i in indices]
        try:
            for future in futures:
                found = future.result()
                for case in found:
                    report(case, options, findings_file)
                    checks.update(case.checks)
                    if options.case is not None and case.first:
                        print(f"{case.store}: exit code {case.first.code}\n"
                              f"{case.first.out}\n{case.first.err}")
                cases += 1
                bad += any(case.findings for case in found)
                slow += any(case.slow for case in found)
        except KeyboardInterrupt:
            print("stopped")
        finally:
            stopping.set()
            pool.shutdown(wait=False, cancel_futures=True)
            for process in list(running):
                process.kill()
    print(f"{cases} cases, {bad} with findings, {slow} slow; {out}/findings.jsonl")
    for name, n in sorted(checks.items()):
        print(f"  {name}: {n}")
    sys.exit(1 if bad else 0)


if __name__ == "__main__":
    signal.signal(signal.SIGTERM, signal.default_int_handler)
    main()
