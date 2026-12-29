#!/usr/bin/env python3
"""Recoveries, pause, resume and add at once on one Mac, with programs that are
killed at any step.

The rules are those of docs/storage-sync-next: The place of a graph, Running a
recovery and Moving a graph (rebuilding-and-recovery.md), Pausing
(retiring-pausing-and-rejoining.md), One engine per database and Configuration
changes (processes-on-one-device.md), and add and The file's lock
(commands-and-configuration.md).

Two commands run at once. Each is pause, resume, rebuild, merge, move, an add
that names another bucket, or an add that asks and gets a yes, since the entry
and the database are at different places. Beside them runs the service with its
engine for this graph, which is killed once and starts again. A command that
waits for the engine lock can give up at any moment. The start of an engine can
fail to write the entry. The graph is syncing, paused or local at the start, a
backup from before a merge was put back, or a rebuild or merge was killed.
COMMANDS=3 in the environment takes three, for several minutes.

This visits every state. It fails if
- the graph doesn't sync when all is done, and no pause or mark is there for ge
  sync status to name with ge sync resume
- the entry and the database name different places when all is done
- a recovery does its step during another one's, or on a graph at another place
  than it checked
- the graph goes to a bucket that only add has named
- anything but resume ends the user's pause, or a change of the file is lost
- add takes back a move or a merge that its question didn't name
- an engine begins to sync after "is paused"
- pause says "is paused" when resume has ended the pause
- a command leaves its mark, or refuses because of it

ACCEPTED lists the cases that occur all the same. RULES lists the rules that
can be left out, with what goes wrong then.

Not modelled: times, power loss, edits of the file by hand, iOS, join, retire,
what the look finds, and the wait for the outcome. The look under the lock and
the step are one moment here. A resume that began before a pause can end it,
and pause can then say that the flag stays set.
"""
import os
import unittest
from collections import deque, namedtuple
from itertools import combinations_with_replacement

# remote stands for the place. paused: None, "user", or "recovery" if there is
# one flag for both. origin: the place and the device id of the database, and
# where it leads
Entry = namedtuple("Entry", "remote paused marks origin", defaults=(None,))
Database = namedtuple("Database", "remote rebuilding repair device")
# looks: it has still to compare the entry with its engine. read: the entry, if
# the engine's start is between reading it and removing the origin
Service = namedtuple("Service", "looks engine bucket read")
# at: its next step. what: "done" or "again". was: what it saw at the check or
# named in its question. file: what it read, without the file's lock
Command = namedtuple("Command", "at what was file")
# file: who holds the file's lock over several steps. said: "is paused" was
# said and holds. kills: of the service, still to come
World = namedtuple("World", "entry db lock file service commands said kills")

NO_MARKS = frozenset()
KILLED = frozenset({"killed"})
SYNCED = Database("old", False, False, 0)
STARTS = {
    "syncing": (Entry("old", None, NO_MARKS), SYNCED),
    "paused": (Entry("old", "user", NO_MARKS), SYNCED),
    "local": (None, SYNCED._replace(remote=None)),
    "put back": (Entry("graph", None, NO_MARKS), SYNCED),
    "rebuild killed": (Entry("old", None, KILLED),
                       SYNCED._replace(rebuilding=True)),
    "merge killed": (Entry("graph", None, KILLED, ("old", 0, "graph")),
                     SYNCED),
}
KINDS = "pause", "resume", "rebuild", "merge", "move", "add", "keep"
ENDED = "ended", "killed"

ACCEPTED = {
    "add named another bucket": "remote-changed asks the user, as meant.",
    "a backup was put back": "remote-changed asks the user, as meant.",
}
# rule: what goes wrong without it, the start and the commands that show it
RULES = {
    "marks beside the pause":
        ("a pause is lost", "syncing", "pause rebuild"),
    "lock of the file": ("a change is lost", "syncing", "pause rebuild"),
    "look after a stop": ("stopped", "syncing", "rebuild"),
    "look after a pause": ("stopped", "syncing", "pause resume"),
    "engine reads the pause":
        ("syncs after 'is paused'", "syncing", "pause"),
    "a start holds the file's lock":
        ("a change is lost", "syncing", "pause move"),
    "no rebuild under the lock":
        ("step during a rebuild", "syncing", "rebuild move"),
    "same place under the lock":
        ("step on another place", "syncing", "move move"),
    "one lock from check to write":
        ("step on another place", "syncing", "move add"),
    "add refuses while a merge waits": ("apart", "local", "merge add"),
    "add looks again after its question":
        ("add takes back what it didn't name", "put back", "merge keep"),
    "who gives up removes its mark": ("leaves its mark", "syncing", "rebuild"),
    "who looks again removes its mark":
        ("refuses because of its own mark", "syncing", "merge"),
    "pause reads again": ("untrue 'is paused'", "syncing", "pause resume"),
}


def wanted(entry):
    """The place that an engine should sync with, or None."""
    return entry and not entry.paused and not entry.marks and \
        entry.remote or None


def service_steps(w, without):
    """Yields the name of each step, the world after it, and a problem."""
    entry, db = w.entry, w.db
    if w.service is None:
        yield "the service starts", w._replace(
            service=Service(True, None, None, None)), None
        return
    looks, engine, bucket, read = w.service

    def now(looks, engine=None, read=None, **changes):
        return w._replace(service=Service(
            looks, engine, bucket if engine else None, read), **changes)

    if w.kills:
        yield "the service is killed", w._replace(
            service=None, kills=w.kills - 1,
            file=None if w.file == "start" else w.file,
            lock=None if w.lock == "engine" else w.lock), None
    if looks:
        want = wanted(entry)
        if engine is None:
            yield "the service looks", w._replace(service=Service(
                False, want and "waits", want, None)), None
        elif engine in ("stops", "leaves") or want == bucket:
            yield "the service finds its engine", now(
                False, engine, read), None
        elif engine == "waits":
            yield "the service ends the waiting engine", now(True), None
        elif engine == "syncs":
            yield "the service stops its engine", now(False, "stops"), None
    if engine == "waits" and w.lock is None:
        yield "the engine locks", now(looks, "locked", lock="engine"), None
    elif engine == "locked":
        pause = entry.paused and without != "engine reads the pause"
        yield "the engine reads the entry", now(
            looks, "leaves" if pause else "reads"), None
    elif engine in ("leaves", "stops"):
        why = "pause" if engine == "leaves" else "stop"
        yield f"the engine has ended, after a {why}", now(
            looks or without != "look after a " + why, lock=None), None
    elif engine == "reads" and not entry.origin:
        yield "the engine syncs", now(looks, "syncs"), (
            "syncs after 'is paused'" if w.said else None)
    elif engine == "reads" and w.file is None:
        if wanted(entry) != bucket:
            yield "the start finds another entry", now(True, lock=None), None
        else:
            holds = without != "a start holds the file's lock"
            here = entry.origin == (db.remote, db.device, entry.remote)
            yield "the start reads the origin", now(
                looks, "steps" if here else "removes", entry,
                file="start" if holds else None), None
    elif engine == "steps":
        yield "the start takes the graph there", now(
            looks, "removes", read, db=db._replace(
                remote=read.remote, repair=False,
                device=db.device + ("merge" in read.remote))), (
            "goes where nobody asked" if "add" in read.remote else None)
    elif engine == "removes":
        free = None if w.file == "start" else w.file
        yield "the start removes the origin", now(
            looks, "syncs", file=free, entry=read._replace(origin=None)), (
            "a change is lost" if read != entry else None)
        yield "the start can't write the file", now(
            looks, "syncs", file=free), None
    elif engine == "syncs" and bucket == db.remote:
        if db.rebuilding:
            yield "the engine finishes the rebuild", w._replace(
                db=db._replace(rebuilding=False)), None
        elif db.repair:
            yield "the engine repairs", w._replace(
                db=db._replace(repair=False)), None


def command_steps(w, i, kind, without):
    """The same for the command i."""
    entry, db, c = w.entry, w.db, w.commands[i]
    target = kind + str(i)
    free = dict(lock=None if w.lock == i else w.lock,
                file=None if w.file == i else w.file)

    def go(at, what=c.what, was=c.was, file=None, **changes):
        new = Command(at, what, was, file)
        commands = w.commands[:i] + (new,) + w.commands[i + 1:]
        return w._replace(commands=commands)._replace(**changes)

    def end(problem=None, **changes):
        return f"{kind} ends", go("ended")._replace(
            **free, **changes), problem

    def save(at, change, holder=None, **changes):
        """Changes the file, which the service watches."""
        if without == "lock of the file" and c.file is None:
            return f"{kind} reads the file", go(c.at, file=(entry,)), None
        old = c.file[0] if c.file else entry
        new = change(old or Entry(None, None, NO_MARKS))
        problem = "a change is lost" if old != entry else None
        if kind != "resume" and entry and entry.paused == "user" and \
                not new.paused:
            problem = "a pause is lost"
        service = w.service and w.service._replace(looks=True)
        return f"{kind} saves, then {at}", go(at)._replace(
            entry=new, service=service, file=holder, **changes), problem

    if c.at in ENDED:
        return
    if c.at != "start":
        yield f"{kind} is killed", go("killed", None, None)._replace(
            **free), None
    if c.at == "wait":
        if w.lock is None:
            yield f"{kind} locks", go("locked", lock=i), None
        if kind == "pause":
            yield end()
        else:
            yield f"{kind} gives up", go("unmark"), None
        return
    if c.at == "done":
        yield end()
        return
    if w.file not in (None, i):
        # Everything that follows reads or changes the file
        return
    if kind == "pause":
        if c.at == "locked":
            true = bool(entry.paused)
            yield end("untrue 'is paused'" if not true and
                      without == "pause reads again" else None, said=true)
        elif entry:
            yield save("wait", lambda e: e._replace(paused="user"))
        else:
            yield end()
    elif kind == "resume":
        if entry:
            yield save("done", lambda e: e._replace(
                paused=None, marks=NO_MARKS), said=False)
        else:
            yield end()
    elif kind in ("add", "keep"):
        yield from add_steps(w, i, kind, without, go, end, save)
    else:
        yield from recovery_steps(w, i, kind, without, go, end, save)


def add_steps(w, i, kind, without, go, end, save):
    """The same for add: "add" names another bucket or makes the graph synced,
    and "keep" asks whether to sync the graph at the path as its own."""
    entry, db, c = w.entry, w.db, w.commands[i]
    seen = db.remote, entry and (entry.remote, entry.origin)
    waits = entry and entry.origin and \
        without != "add refuses while a merge waits"
    if kind == "keep":
        if c.at == "asked":
            if c.was != seen and \
                    without != "add looks again after its question":
                yield end()
                return
            name, new, problem = save("done", lambda e: e._replace(
                remote=db.remote, origin=None))
            if entry.origin and c.was[1][1] != entry.origin:
                problem = "add takes back what it didn't name"
            yield name, new, problem
        elif entry and db.remote and entry.remote != db.remote:
            yield "add asks", go("asked", None, seen), None
        else:
            yield end()
    elif c.at == "name":
        yield save("done", lambda e: e._replace(
            remote=db.remote if c.what else "add" + str(i), origin=None))
    elif db.remote:
        yield "add names another bucket", go("name", file=None)._replace(
            file=i), None
    elif waits:
        yield end()
    else:
        yield "add makes the graph synced", go("name", "local")._replace(
            file=i, db=db._replace(
                remote="add" + str(i), device=db.device + 1)), None


def recovery_steps(w, i, kind, without, go, end, save):
    """The same for a rebuild, a merge or a move."""
    entry, db, c = w.entry, w.db, w.commands[i]
    target = kind + str(i)
    names = db.remote, entry and entry.remote
    one = without == "marks beside the pause"

    def request():
        return save("unmark", lambda e: e._replace(remote=target, origin=(
            db.remote, db.device, target)))

    if c.at == "start":
        if kind == "rebuild":
            yield "rebuild checks", go("mark"), None
        elif entry and (entry.paused or entry.marks):
            yield end("refuses because of its own mark"
                      if i in entry.marks else None)
        elif db.rebuilding or entry and entry.origin or \
                kind == "move" and not db.remote:
            yield end()
        else:
            look = db.remote and names[0] == names[1]
            yield f"{kind} checks", go(
                "look" if look else "mark", None, names), None
    elif c.at == "look":
        yield f"{kind} asks for the look", go(
            "mark", db=db._replace(repair=True)), None
    elif c.at == "mark":
        if not entry:
            yield f"{kind} sets no mark", go("wait"), None
        elif one:
            yield save("wait", lambda e: e._replace(
                paused=e.paused or "recovery"))
        else:
            yield save("wait", lambda e: e._replace(marks=e.marks | {i}))
    elif c.at == "locked" and kind == "rebuild":
        yield "rebuild does its step", go(
            "fill", "done", db=db._replace(rebuilding=True)), None
    elif c.at == "locked":
        bad = [(rule, problem) for rule, problem, true in (
            ("no rebuild under the lock", "step during a rebuild",
             db.rebuilding),
            ("same place under the lock", "step on another place",
             names != c.was or entry and entry.origin)) if true]
        if any(rule != without for rule, _ in bad):
            yield f"{kind} finds a change", go("unmark"), None
            return
        if without == "one lock from check to write":
            yield f"{kind} finds no change", go("write"), None
        elif bad:
            yield f"{kind} does its step", w, bad[0][1]
        else:
            yield request()
        if db.remote:
            yield f"{kind} has to look again", go("unmark", "again"), None
    elif c.at == "write":
        name, new, problem = request()
        yield name, new, problem or (
            "step on another place" if names != c.was else None)
    elif c.at == "fill":
        yield "rebuild fills the tables", go(
            "unmark", db=db._replace(rebuilding=False)), None
    elif c.at == "unmark":
        # A request that was written counts as done
        done = c.what == "done" or entry and entry.origin and \
            entry.origin[2] == target or names[0] == target
        rule = None if done else "who looks again removes its mark" \
            if c.what == "again" else "who gives up removes its mark"
        if not entry or without == rule is not None:
            yield f"{kind} goes on", go("left"), None
        elif one:
            yield save("left", lambda e: e._replace(paused=None))
        else:
            yield save("left", lambda e: e._replace(marks=e.marks - {i}))
    elif c.what == "again":
        yield f"{kind} starts again", go("start", None, None)._replace(
            lock=None if w.lock == i else w.lock), None
    else:
        yield end("leaves its mark" if entry and i in entry.marks else None)


def at_rest(w):
    """What is wrong when no program has anything left to do."""
    want = wanted(w.entry)
    if not want:
        return None
    if not w.service.engine:
        return "stopped"
    if want == w.db.remote:
        return None
    return "add named another bucket" if "add" in want else \
        "a backup was put back" if (want, w.db.remote) == (
            "graph", "old") and not w.entry.origin else "apart"


def explore(start, kinds, without=None):
    """Returns the number of states, and the steps to each problem."""
    entry, db = STARTS[start]
    first = World(entry, db, None, None, Service(True, None, None, None),
                  (Command("start", None, None, None),) * len(kinds),
                  bool(entry and entry.paused), 1)
    came, found, todo = {first: None}, {}, deque([first])

    def way(w, *names):
        while came[w]:
            w, name = came[w]
            names = (name,) + names
        return names

    while todo:
        w = todo.popleft()
        steps = list(service_steps(w, without))
        if w.service and all(c.at in ENDED for c in w.commands) and all(
                name == "the service is killed" for name, _, _ in steps):
            problem = at_rest(w)
            if problem and problem not in found:
                found[problem] = way(w)
        for i, kind in enumerate(kinds):
            steps += command_steps(w, i, kind, without)
        for name, new, problem in steps:
            if problem and problem not in found:
                found[problem] = way(w, name)
            if new not in came:
                came[new] = w, name
                todo.append(new)
    return len(came), found


class RecoveryMarks(unittest.TestCase):
    def test_only_the_accepted_cases_occur(self):
        seen = set()
        for n in range(1, int(os.environ.get("COMMANDS", 2)) + 1):
            for kinds in combinations_with_replacement(KINDS, n):
                for start in STARTS:
                    with self.subTest(start=start, kinds=kinds):
                        found = explore(start, kinds)[1]
                        seen |= set(found)
                        self.assertEqual({}, {
                            problem: way for problem, way in found.items()
                            if problem not in ACCEPTED})
        self.assertEqual(set(ACCEPTED), seen)

    def test_each_rule_is_needed(self):
        for rule, (problem, start, kinds) in RULES.items():
            with self.subTest(rule):
                self.assertIn(problem, explore(start, kinds.split(), rule)[1])


if __name__ == "__main__":
    unittest.main()
