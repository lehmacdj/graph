"""What the answers to the questions of an import do to what it read, worked out
from docs/storage-sync-next/imports-types-and-migration.md ("Settling what has
no place") and not from the importer."""
import collections
import copy
import itertools
import math
import os
import re
import sqlite3

import rules
from rules import DATES, HASHES, ORIGIN, ROOT, UNDER_ROOT, URLS

PLACE = "migrated-nodes"


class Made:
    """The nodes that the fixes made in a new graph, by their labels"""

    def __init__(self, path, known):
        db = sqlite3.connect("file:%s/graph.sqlite3?mode=ro" % path, uri=True)
        out = {}
        for s, t, o in db.execute(
                "SELECT s, CAST(inline AS TEXT), o FROM edge JOIN data ON "
                "l = data.n WHERE inline IS NOT NULL"):
            out.setdefault(s, []).append((t, o))
        db.close()
        places = [o for t, o in out.get(ORIGIN, ())
                  if t == PLACE and o not in known]
        self.places, self.by_label = places, {}
        for t, o in (out.get(places[0], ()) if places else ()):
            self.by_label.setdefault(t, []).append(o)

    def ids(self):
        return {o for os_ in self.by_label.values() for o in os_} | set(
            self.places)

    def best(self, judge):
        """What judge gives for what each new node may be, where it has the
        lowest number: several nodes can have the same label. Many of those are
        tried one label after the other."""
        orders = {t: [list(ids) for ids in itertools.permutations(sorted(n))]
                  for t, n in sorted(self.by_label.items())}
        if math.prod(map(len, orders.values())) <= 200:
            steps = [[dict(zip(orders, way))
                      for way in itertools.product(*orders.values())]]
        else:
            steps = [[{t: way} for way in ways] for t, ways in orders.items()
                     if len(ways) > 1]
        way, best = {t: ways[0] for t, ways in orders.items()}, None
        for step in steps:
            for change in step:
                now = judge(way | change)
                if best is None or now[0] < best[0]:
                    best, found = now, change
                if not best[0]:
                    return best
            way |= found
        return best


def name(n, dates):
    if not dates:
        return {DATES: "import-dates", HASHES: "file-hashes",
                URLS: "import-urls"}[n]
    date = min(dates)
    return "the %s %s" % ({4: "year", 7: "month"}.get(len(date), "day"), date)


def unused(taken, label):
    return next(t for t in itertools.chain([label], (
        "%s (%d)" % (label, i) for i in itertools.count(2))) if t not in taken)


def settle(source, keeps, place, ways):
    """The graph as if it had been put right before. keeps(kind, what) says
    what was answered on a case. place is the node for the new ones, and ways
    has the nodes for each label below it."""
    new = copy.copy(source)
    new.nodes, new.edges = set(source.nodes), set(source.edges)
    new.data, new.orphans = dict(source.data), set(source.orphans)
    new.bad_data, new.unreadable, new.unknown_fields = set(), set(), set()
    new.damage = []
    files = {n: source.data_file(n) for n in source.nodes}
    new.data_file = files.get
    left = {t: list(ids) for t, ids in ways.items()}

    def make(label):
        ids = left.get(label) or ["missing: %s" % label]
        n = ids.pop(0)
        new.nodes.update((n, place))
        new.edges.update(((ORIGIN, PLACE, place), (place, label, n)))
        return n

    def move_data(a, b):
        new.data[b], files[b] = new.data.pop(a), files[a]

    # Data whose name differs in capitals
    pairs = sorted((n, o) for o in new.orphans for n in new.nodes - set(
        new.data) - source.awaited() if n.lower() == o.lower())
    for n, o in pairs:
        doubt = sum(m == n or p == o for m, p in pairs) > 1
        if keeps("in doubt" if doubt else "capitals", o + n) and \
                o in new.orphans and n not in new.data:
            new.orphans.remove(o)
            files[n] = source.data_file(o)
            with open(files[n], "rb") as f:
                new.data[n] = f.read()

    # A system node with other uses is no date any more
    def in_doubt():
        x = rules.Expected(new, True, settled=False)
        return x, x.as_date | ({URLS} & set(x.days) if any(
            s == URLS and (s, t, o) not in x.valid and
            rules.split_url(t) is None for s, t, o in new.edges) else set())
    harmless = set()
    while (found := in_doubt())[1]:
        gone = {e for e in found[0].chain_edges if e[2] in found[1]}
        # Without its other uses, import-urls may be a date that gives no times
        harmless |= {e for e in gone - found[0].valid if e[2] == URLS}
        new.edges -= gone
    x = found[0]

    # What is left out, and in use
    uses = collections.defaultdict(set)
    for e in new.edges:
        if e in x.moved:
            uses[e[0] if e[0] in x.left_out else e[2]].add(e)
        elif e[0] == URLS and rules.split_url(e[1]) is None:
            uses[URLS].add(e)
    for n in x.gone & set(new.data):
        uses[n] |= set()
    kept = [n for n in sorted(uses) if keeps("in use", n)]
    needed = set(kept) | {e[2] for n in kept for e in uses[n]
                          if e[2] in x.left_out}
    instead = {n: make("from " + name(n, x.days.get(n)))
               for n in sorted(needed)}
    # A new node was created when the one that it stands for was
    for e in x.valid:
        if e[2] in instead and re.match(rules.SHAPES[3], e[1]):
            new.edges.remove(e)
            new.edges.add((*e[:2], instead[e[2]]))
    for n, edges in uses.items():
        new.edges -= edges
        for s, t, o in edges if n in kept else ():
            # An edge out of import-urls is no import, but what it leads to
            # may well be there, and import-urls itself is
            new.edges.add((instead.get(s, s), t, instead[o] if o in instead
                           and o in x.left_out else o))
        if n in new.data and n in x.gone:
            if n in kept:
                move_data(n, instead[n])
            else:
                del new.data[n]
    # The edge to the place of the new nodes is a use of the origin too
    while instead and (found := in_doubt())[1]:
        new.edges -= {e for e in found[0].chain_edges if e[2] in found[1]}
    if URLS in uses:
        again = copy.copy(new)
        again.edges = new.edges | harmless
        # not if a URL or an edge that is kept is another use
        if URLS not in rules.Expected(again, True, settled=False).as_date:
            new.edges |= harmless

    for n in sorted(rules.OF_NODE_FILES & rules.FIXED_DATA & set(new.data)):
        move_data(n, make("data of " + n))
    left_out = rules.Expected(new, True, settled=False).left_out
    for s, t, o in sorted(new.edges):
        if "\0" in t and not left_out & {s, o}:
            new.edges.remove((s, t, o))
            taken = {b for a, b, c in new.edges if a == s} | set(
                UNDER_ROOT) if s == ROOT else {
                b for a, b, c in new.edges if (a, c) == (s, o)}
            new.edges.add((s, unused(taken, t.replace("\0", "")), o))
    # (several edges with one name keep having one)
    taken = {b for a, b, _ in new.edges if a == ROOT}
    for s, t, o in sorted(new.edges):
        if s == ROOT and UNDER_ROOT.get(t, o) != o:
            new.edges.remove((s, t, o))
            new.edges.add((s, unused(taken, t), o))
    ids = {n: make("instead of " + n)
           for n in sorted(new.nodes & rules.NOT_IN_NODE_FILES)}
    new.nodes = {ids.get(n, n) for n in new.nodes}
    new.edges = {(ids.get(s, s), t, ids.get(o, o)) for s, t, o in new.edges}
    for n in ids:
        if n in new.data:
            move_data(n, ids[n])
    return new, [t for t, ids in left.items() if ids]
