#!/usr/bin/env python3
"""Two copies of a local graph are added to an empty place in a bucket.

The rules are those of docs/storage-sync-next/encryption.md (Keys when a graph
is first synced, joined or merged) and commands-and-configuration.md (add).
`ge sync add` looks into the bucket and refuses if anything is there. If it
can't look, it goes on. It draws a new device id and sets a flag. While the
flag is set, the engine lists the place, creates the directory if nothing is
there, and goes on only if the directory is its own. A copy that is refused
or stopped can merge into the graph that is there.

Each copy is on a device with its own Keychain. If that holds no key for the
graph, `add` stores a new one before its local step, and may stop then.
iCloud Keychain brings any key to the other device at any time, or not yet.
Of several keys, `add` takes the one with the smallest id. A merge needs the
key of the graph that is there. There can also be two empty places, in
different buckets.

This visits every state. Each request is a step. A write can fail, lose its
answer, or land late, engines stop at any step, and a third device joins as
soon as there is a directory. Options add a disk that goes back to before
`add`, a copy made after `add`, and a directory that the bucket loses.

A graph that the check has stopped has sent nothing, so a move or a merge
takes it away without a look at its bucket. While the check hasn't ended, the
user may still take it to the other place, after a look that says that it
isn't complete.

It fails if
- both copies go on in one place without a merge
- a graph could leave without a look, though the directory is its own, so that
  others may have joined and sent edits
- a device goes on with another key than the directory's
- from some state no steps lead to one where the edits of both copies are in a
  bucket

Options, off in the controls
  new_id       add draws a new device id. Off: the copies keep theirs
  conditional  the directory is created only if there is none
  smallest     add takes one of several keys. Off: it refuses
  among        the own id is enough among others in the directory
  waits        only a graph that was stopped leaves without a look. Off: every
               one whose check hasn't ended
"""
import unittest
from collections import deque, namedtuple

# phase: local, looked, pending, synced. at: the engine's next step. keys: the
# Keychain of its device. to: the place that it was last added to. told: its
# database says that it was stopped.
Copy = namedtuple("Copy", "phase id key at merged stopped edits keys to told")
Place = namedtuple("Place", "directory key statuses edits")
World = namedtuple("World", "copies places late joined faults")

NOTHING = Place(frozenset(), None, frozenset(), frozenset())


def start(keys, faults, places):
    """With the keys KK, both devices have one already. Otherwise these are the
    ones that they would store."""
    has = frozenset("K") if keys == "KK" else frozenset()
    return World(tuple(
        Copy("local", "local", None, "list", False, False,
             frozenset({"shared", name}), has, 0, False)
        for name in "AB"), (NOTHING,) * places, frozenset(), False, faults)


def nonempty(place):
    return bool(place.directory or place.statuses or place.edits)


def steps(w, draws, new_id=True, conditional=True, among=True, smallest=True):
    """Yields the name of each step and the world after it."""
    def put(n, place, **changes):
        places = w.places[:n] + (place,) + w.places[n + 1:]
        return w._replace(places=places, **changes)

    def create(id, key, n):
        place = w.places[n]
        if place.directory and conditional:
            return None
        return place._replace(directory=frozenset({id}), key=key)

    for late in w.late:
        n = late[2]
        yield f"the late directory of {late[0]} lands", put(
            n, create(*late) or w.places[n], late=w.late - {late})
    first = w.places[0]
    if first.directory and not w.joined:
        yield "C joins", put(0, first._replace(
            directory=first.directory | {"C"}), joined=True)
    if "loss" in w.faults and first.directory:
        yield "the directory is lost", put(
            0, first._replace(directory=frozenset(), key=None),
            faults=w.faults - {"loss"})
    for i, c in enumerate(w.copies):
        place = w.places[c.to]

        def to(place=place, late=w.late, faults=w.faults, **changes):
            copies = list(w.copies)
            copies[i] = c._replace(**changes)
            return put(c.to, place, copies=tuple(copies), late=late,
                       faults=faults)
        name = "AB"[i] if i < 2 else "A's copy"
        for key in frozenset().union(*(o.keys for o in w.copies)) - c.keys:
            yield f"{key} arrives at {name}", to(keys=c.keys | {key})
        # An id is drawn once for each add and each merge.
        drawn = name + str(sum(ch == "+" for ch in c.id) + 1) + "+" * (
            c.id.count("+") + 1)
        if c.phase == "local" and not c.stopped:
            for n, there in enumerate(w.places):
                yield f"{name} can't look into {n}", to(phase="looked", to=n)
                if nonempty(there):
                    yield f"{name} is refused by {n}", to(stopped=True, to=n)
                else:
                    yield f"{name} finds {n} empty", to(phase="looked", to=n)
        elif c.phase == "looked":
            yield f"{name}'s add stops", to(phase="local")
            if not c.keys:
                yield f"{name} stores {draws[i]}", to(
                    keys=frozenset(draws[i]))
            elif smallest or len(c.keys) == 1:
                yield f"{name} is added with {min(c.keys)}", to(
                    phase="pending", id=drawn if new_id else c.id, at="list",
                    key=min(c.keys))
        elif c.phase == "pending" and not c.stopped and c.key in c.keys:
            if c.at != "list":
                yield f"{name}'s engine starts again", to(at="list")
            if c.at == "list":
                yield f"{name} lists", to(
                    at="read" if nonempty(place) else "create")
            elif c.at == "create":
                made = create(c.id, c.key, c.to)
                yield f"{name}'s create fails", to(at="unclear")
                yield f"{name}'s create is late", to(
                    at="unclear", late=w.late | {(c.id, c.key, c.to)})
                if made:
                    yield f"{name} creates", to(place=made, at="own")
                    yield f"{name} creates without an answer", to(
                        place=made, at="unclear")
                else:
                    yield f"{name}'s create is refused", to(at="read")
            elif c.at in ("read", "unclear"):
                own = place.key == c.key and (
                    c.id in place.directory if among else
                    place.directory == {c.id})
                if own:
                    yield f"{name} finds its directory", to(at="own")
                elif not place.directory and c.at == "unclear":
                    yield f"{name} finds no directory", to(at="list")
                else:
                    yield f"{name} stops", to(
                        stopped=True, at="list", told=True)
            else:
                yield f"{name} goes on", to(
                    phase="synced", at="enter", told=False)
        elif c.phase == "synced" and c.key in c.keys:
            if c.at == "enter" and place.directory:
                yield f"{name} is in the directory", to(at="status", place=(
                    place._replace(directory=place.directory | {c.id})))
            elif c.at == "enter":
                yield f"{name} writes the directory again", to(
                    at="status", place=place._replace(key=c.key, directory=(
                        place.statuses | {c.id})))
            elif c.at == "status":
                yield f"{name} writes its status", to(
                    at="upload",
                    place=place._replace(statuses=place.statuses | {c.id}))
            elif not c.edits <= place.edits:
                yield f"{name} uploads", to(
                    place=place._replace(edits=place.edits | c.edits))
        if c.phase == "pending" and len(w.places) > 1:
            yield f"{name} moves", to(
                to=1 - c.to, at="list", stopped=False, told=False)
        if c.stopped:
            yield f"{name} starts again", to(stopped=False)
            if place.directory and place.key in c.keys:
                yield f"{name} merges", to(
                    phase="synced", id=drawn, key=place.key, at="enter",
                    merged=True, stopped=False, told=False)
        if "disk" in w.faults and i == 0 and c.phase != "local":
            yield f"{name}'s disk goes back to before add", to(
                phase="local", id="local" + "+" * c.id.count("+"), at="list",
                key=None, merged=False, stopped=False, told=False,
                faults=w.faults - {"disk"})
        if "copy" in w.faults and c.phase == "pending" and i == 0:
            yield f"{name} is copied to another device", w._replace(
                copies=w.copies + (c._replace(at="list", keys=frozenset()),),
                faults=w.faults - {"copy"})


def problem(w, waits):
    for c in w.copies:
        if c.phase == "pending" and (c.told or not waits) and \
                c.id in w.places[c.to].directory:
            return "leaves without a look"
    for n, place in enumerate(w.places):
        here = [c for c in w.copies if c.phase == "synced" and c.to == n]
        first = [c for c in here if not c.merged]
        if (len({c.id for c in first}) > 1
                or len([c for c in w.copies[:2] if c in first]) > 1):
            return "both go on"
        if any(place.key not in (None, c.key) for c in here):
            return "two keys"
    return None


def explore(keys="KK", faults=(), places=1, waits=True, **options):
    """Returns the number of states, a problem with the steps to it or None,
    and the steps to a state without a way on or None."""
    first = start(keys, frozenset(faults), places)
    came, back, todo = {first: None}, {first: []}, deque([first])

    def way(w):
        names = []
        while came[w]:
            name, w = came[w]
            names.append(name)
        return names[::-1]

    while todo:
        w = todo.popleft()
        if problem(w, waits):
            return len(came), (problem(w, waits), way(w)), None
        for name, new in steps(w, keys, **options):
            if new not in came:
                came[new] = name, w
                back[new] = []
                todo.append(new)
            back[new].append(w)
    good = [w for w in came if {"shared", "A", "B"} <= frozenset().union(
        *(place.edits for place in w.places))]
    reach = set(good)
    while good:
        for w in back[good.pop()]:
            if w not in reach:
                reach.add(w)
                good.append(w)
    stuck = next((w for w in came if w not in reach), None)
    return len(came), None, stuck and way(stuck)


class FirstSync(unittest.TestCase):
    def test_one_copy_goes_on_and_the_other_can_merge(self):
        for keys in "KK", "KL", "LK":
            for faults, places in (
                    ((), 1), (("disk",), 1), (("copy",), 1), ((), 2)):
                with self.subTest(keys=keys, faults=faults, places=places):
                    _, found, stuck = explore(keys, faults, places)
                    self.assertIsNone(found)
                    self.assertIsNone(stuck)

    def test_controls(self):
        self.assertEqual("both go on", explore(new_id=False)[1][0])
        self.assertIsNotNone(explore("KL", conditional=False)[1])
        self.assertIsNotNone(explore("KL", smallest=False)[2])
        self.assertEqual("leaves without a look", explore(waits=False)[1][0])


if __name__ == "__main__":
    unittest.main()
