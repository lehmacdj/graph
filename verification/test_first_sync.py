#!/usr/bin/env python3
"""Two copies of a local graph are added to one empty place in a bucket.

The rules are those of docs/storage-sync-next/encryption.md (Keys when a graph
is first synced, joined or merged) and commands-and-configuration.md (add).
`ge sync add` looks into the bucket and refuses if anything is there. If it
can't look, it goes on. It draws a new device id and sets a flag. While the
flag is set, the engine lists the place, creates the directory if nothing is
there, and goes on only if the directory is its own. A copy that is refused
or stopped can merge into the graph that is there.

This visits every state. Each request is a step. A write can fail, lose its
answer, or land late, engines stop at any step, and a third device joins as
soon as there is a directory. Options add a disk that goes back to before
`add`, a copy made after `add`, and a directory that the bucket loses.

It fails if
- both copies go on without a merge
- a device goes on with another key than the directory's
- from some state no steps lead to a bucket that holds both copies' edits

Options, off in the controls
  new_id       add draws a new device id. Off: the copies keep theirs
  conditional  the directory is created only if there is none
  among        the own id is enough among others in the directory
"""
import unittest
from collections import deque, namedtuple

# phase: local, looked, pending, synced. at: the engine's next step.
Copy = namedtuple("Copy", "phase id key at merged stopped edits")
Place = namedtuple("Place", "directory key statuses edits")
World = namedtuple("World", "copies place late joined faults")

NOTHING = Place(frozenset(), None, frozenset(), frozenset())


def start(keys, faults):
    return World(tuple(
        Copy("local", "local", key, "list", False, False,
             frozenset({"shared", name}))
        for name, key in zip("AB", keys)), NOTHING, frozenset(), False, faults)


def nonempty(place):
    return bool(place.directory or place.statuses or place.edits)


def steps(w, new_id=True, conditional=True, among=True):
    """Yields the name of each step and the world after it."""
    place = w.place

    def create(id, key):
        if place.directory and conditional:
            return None
        return place._replace(directory=frozenset({id}), key=key)

    for late in w.late:
        made = create(*late)
        yield f"the late directory of {late[0]} lands", w._replace(
            late=w.late - {late}, place=made or place)
    if place.directory and not w.joined:
        yield "C joins", w._replace(joined=True, place=place._replace(
            directory=place.directory | {"C"}))
    if "loss" in w.faults and place.directory:
        yield "the directory is lost", w._replace(
            faults=w.faults - {"loss"},
            place=place._replace(directory=frozenset(), key=None))
    for i, c in enumerate(w.copies):
        def to(place=place, late=w.late, faults=w.faults, **changes):
            copies = list(w.copies)
            copies[i] = c._replace(**changes)
            return w._replace(copies=tuple(copies), place=place, late=late,
                              faults=faults)
        name = "AB"[i] if i < 2 else "A's copy"
        # An id is drawn once for each add and each merge.
        drawn = name + str(sum(ch == "+" for ch in c.id) + 1) + "+" * (
            c.id.count("+") + 1)
        if c.phase == "local":
            yield f"{name} can't look", to(phase="looked")
            if nonempty(place):
                yield f"{name} is refused", to(stopped=True)
            else:
                yield f"{name} finds nothing", to(phase="looked")
        elif c.phase == "looked":
            yield f"{name} is added", to(
                phase="pending", id=drawn if new_id else c.id, at="list",
                stopped=False)
        elif c.phase == "pending" and not c.stopped:
            if c.at != "list":
                yield f"{name}'s engine starts again", to(at="list")
            if c.at == "list":
                yield f"{name} lists", to(
                    at="read" if nonempty(place) else "create")
            elif c.at == "create":
                made = create(c.id, c.key)
                yield f"{name}'s create fails", to(at="unclear")
                yield f"{name}'s create is late", to(
                    at="unclear", late=w.late | {(c.id, c.key)})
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
                    yield f"{name} stops", to(stopped=True, at="list")
            else:
                yield f"{name} goes on", to(phase="synced", at="enter")
        elif c.phase == "synced":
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
        if c.stopped:
            yield f"{name} starts again", to(stopped=False)
            if place.directory:
                # The directory's key has arrived in the Keychain.
                yield f"{name} merges", to(
                    phase="synced", id=drawn, key=place.key, at="enter",
                    merged=True, stopped=False)
        if "disk" in w.faults and i == 0 and c.phase != "local":
            yield f"{name}'s disk goes back to before add", to(
                phase="local", id="local" + "+" * c.id.count("+"), at="list",
                merged=False, stopped=False, faults=w.faults - {"disk"})
        if "copy" in w.faults and c.phase == "pending" and i == 0:
            yield f"{name} is copied", w._replace(
                copies=w.copies + (c._replace(at="list"),),
                faults=w.faults - {"copy"})


def problem(w):
    first = {c.id for c in w.copies if c.phase == "synced" and not c.merged}
    alive = [c for c in w.copies[:2] if c.phase == "synced" and not c.merged]
    if len(alive) > 1 or len(first) > 1:
        return "both go on"
    if any(c.phase == "synced" and w.place.key not in (None, c.key)
           for c in w.copies):
        return "two keys"
    return None


def explore(keys="KK", faults=(), **options):
    """Returns the number of states, a problem with the steps to it or None,
    and the steps to a state without a way on or None."""
    first = start(keys, frozenset(faults))
    came, back, todo = {first: None}, {first: []}, deque([first])

    def way(w):
        names = []
        while came[w]:
            name, w = came[w]
            names.append(name)
        return names[::-1]

    while todo:
        w = todo.popleft()
        if problem(w):
            return len(came), (problem(w), way(w)), None
        for name, new in steps(w, **options):
            if new not in came:
                came[new] = name, w
                back[new] = []
                todo.append(new)
            back[new].append(w)
    good = [w for w in came if {"shared", "A", "B"} <= w.place.edits]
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
        for keys in "KK", "KL":
            for faults in (), ("disk",), ("copy",):
                with self.subTest(keys=keys, faults=faults):
                    _, found, stuck = explore(keys, faults)
                    self.assertIsNone(found)
                    self.assertIsNone(stuck)

    def test_controls(self):
        self.assertEqual("both go on", explore(new_id=False)[1][0])
        self.assertIsNotNone(explore("KL", conditional=False)[1])


if __name__ == "__main__":
    unittest.main()
