#!/usr/bin/env python3
"""Does a rebuild correct what an older program judged wrongly?

The rules are in docs/storage-sync-next: Rebuilding in
rebuilding-and-recovery.md, Applying received changes and Tombstones in
writing-and-applying-changes.md, and the table change in local-database.md.

An old program receives changes, and takes some for valid, invalid or unknown
that aren't. The new program rebuilds, can be stopped after any change, and
then retries the changes that wait. It has to come out as a device that has
always had the new program: with the same facts, tombstones, states and
columns. Changes add tags and kill tags, also of changes that come later or
never. An invalid or unknown one names nothing.

Rules, each of which is left out once
  first    all changes are judged before the first one is applied. Without
           it, an invalid one is judged when its turn comes, and a kill that
           is applied before that leaves no tombstone
  fill     a change that gets state 1 or 2 has its columns set as on arrival
  unknown  one that the program doesn't fully know gets state 2, and stays
           out of the refusal
  anew     changes in state 4 are judged at all
"""
import random
import unittest

NAMED, READY, WAITS, APPLIED, INVALID = range(5)
RULES = "first", "fill", "unknown", "anew"
NEW = {"valid": APPLIED, "unknown": WAITS, "invalid": INVALID}


class Refused(Exception):
    pass


class Database:
    def __init__(self, changes, broken=()):
        self.changes, self.broken = changes, broken
        self.state, self.columns = {}, {}
        self.facts, self.dead = set(), set()

    def name(self, i):
        self.state.setdefault(i, NAMED)

    def judge(self, i, verdict):
        """What arrival does with the columns. An invalid one keeps its
        device."""
        self.columns[i] = {"valid": "all", "unknown": "none",
                           "invalid": "device"}[verdict]
        return {"valid": READY, "unknown": WAITS, "invalid": INVALID}[verdict]

    def apply(self, i):
        adds, kills, previous = self.changes[i]
        self.name(previous)
        for tag in kills:
            self.name(tag[0])
            self.facts.discard(tag)
            if self.state[tag[0]] not in (APPLIED, INVALID):
                self.dead.add(tag)
        self.facts |= {(i, k) for k in range(adds)} - self.dead
        self.dead = {t for t in self.dead if t[0] != i}
        self.state[i] = APPLIED

    def receive(self, i, verdict):
        self.state[i] = self.judge(i, verdict)
        if self.state[i] == READY:
            self.apply(i)
        elif self.state[i] == INVALID:
            self.dead = {t for t in self.dead if t[0] != i}

    def rebuild(self, new, order, rng):
        held = [i for i in order if self.state[i] in (READY, APPLIED)]
        if any(new[i] == "unknown" for i in held):
            raise Refused
        self.facts, self.dead = set(), set()
        for i in held:
            self.state[i] = READY
        wrong = [i for i in order if self.state[i] == INVALID]
        if "anew" not in self.broken:
            for i in wrong:
                if "first" not in self.broken:
                    self.again(i, new[i])
        while True:     # Each round is a program that is stopped or gets done.
            ready = [i for i in order if self.state[i] == READY or
                     "first" in self.broken and i in wrong and
                     self.state[i] == INVALID and new[i] != "invalid"]
            if not ready:
                return
            for i in ready[:rng.randint(1, len(ready))]:
                if new[i] == "valid" or self.state[i] != READY:
                    if self.state[i] == INVALID:
                        self.again(i, new[i])
                    if self.state[i] == READY:
                        self.apply(i)
                else:
                    self.receive(i, new[i])

    def again(self, i, verdict):
        if verdict == "unknown" and "unknown" in self.broken:
            raise Refused
        before = self.columns[i]
        self.state[i] = self.judge(i, verdict)
        if "fill" in self.broken:
            self.columns[i] = before

    def retry(self, new, order):
        for i in order:
            if self.state[i] == WAITS and new[i] != "unknown":
                self.receive(i, new[i])


def run(seed, broken=()):
    rng = random.Random(seed)
    count = rng.randint(2, 7)
    # The last two never arrive.
    ids = range(count + 2)
    changes = {i: (rng.randint(0, 2), [
        (rng.choice([j for j in ids if j != i]), rng.randint(0, 1))
        for _ in range(rng.randint(0, 3))], rng.choice(ids)) for i in ids}
    order = rng.sample(range(count), count)
    verdicts = "valid", "valid", "invalid", "unknown"
    old, new = ({i: rng.choice(verdicts) for i in order} for _ in range(2))
    a, b = Database(changes, broken), Database(changes)
    for i in order:
        a.receive(i, old[i])
        b.receive(i, new[i])
    wrong = any(old[i] == "invalid" != new[i] for i in order)
    try:
        a.rebuild(new, order, rng)
    except Refused:
        # Only what was applied and can't be read any more may stop it.
        fair = any(old[i] == "valid" and new[i] == "unknown" for i in order)
        return None if fair else "refused", wrong
    a.retry(new, order)
    if a.facts != b.facts:
        return "facts", wrong
    # The old program can have named more, which harms nothing.
    if a.dead != b.dead or any(a.state.get(i) != s for i, s in
                               b.state.items()):
        return "tombstones or states", wrong
    return "columns" if a.columns != b.columns else None, wrong


class Rebuild(unittest.TestCase):
    def test_as_if_it_had_never_been_wrong(self):
        results = [run(seed) for seed in range(20000)]
        self.assertEqual([s for s, r in enumerate(results) if r[0]], [])
        self.assertGreater(sum(r[1] for r in results), 5000)

    def test_each_rule_is_needed(self):
        found = {rule: {run(seed, (rule,))[0] for seed in range(3000)}
                 for rule in RULES}
        self.assertIn("facts", found["first"])
        self.assertIn("facts", found["anew"])
        self.assertIn("columns", found["fill"])
        self.assertIn("refused", found["unknown"])


if __name__ == "__main__":
    unittest.main()
