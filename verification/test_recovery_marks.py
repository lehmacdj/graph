#!/usr/bin/env python3
"""Recoveries, pause and resume at once on one Mac, with programs that are
killed at any step.

The rules are those of docs/storage-sync-next: Running a recovery and Moving a
graph (rebuilding-and-recovery.md), Pausing
(retiring-pausing-and-rejoining.md), One engine per database
(processes-on-one-device.md) and Reloading (commands-and-configuration.md).

Two commands run at once, each of them pause, resume, rebuild, merge, move or
add, which changes the entry to another bucket. Beside them runs the service
with its engine for this graph, which is killed once and starts again. A
command that waits for the engine lock can give up at any moment. The graph
is syncing, paused or local at the start, or a rebuild or merge was killed.
COMMANDS=3 in the environment takes three, for a little over a minute.

This visits every state. It fails if
- the graph doesn't sync when all is done, and no pause, mark or unfinished
  merge is there for ge sync status to name with ge sync resume
- the entry and the database name different buckets when all is done
- a recovery does its step during another one's, during an unfinished merge,
  or on a graph with another bucket than it checked
- the graph moves to a bucket that only add has named
- anything but resume ends the user's pause, or a change of the file is lost
- an engine begins to sync after "is paused", or during an unfinished merge
- pause says "is paused" when resume has ended the pause
- a command leaves its mark, or refuses because of it

ACCEPTED lists the cases that occur all the same. RULES lists the rules that
can be left out, with what goes wrong then.

An engine that finds merge_remote no longer counts as the entry's engine once
it has let go of the lock. The text doesn't say so.

Not modelled: times, power loss, a full disk, a file that can't be written,
edits of it by hand, iOS, join, retire, a repair without a move, what the look
finds, and the wait for the outcome. The look under the lock and the step are
one moment here, though add could come between them. A resume that began
before a pause can end it, and pause can then say that the flag stays set.
"""
import os
import unittest
from collections import deque, namedtuple
from itertools import combinations_with_replacement

# paused: None, "user", or "recovery" if there is one flag for both
Entry = namedtuple("Entry", "remote paused marks")
# request: repair_remote. merging: merge_remote
Database = namedtuple("Database", "remote rebuilding request merging")
# looks: it has still to compare the entry with its engine
Service = namedtuple("Service", "looks engine bucket")
# at: its next step. what: a merge to finish, or "again". was: the buckets at
# the check. file: what it read, without the file's lock
Command = namedtuple("Command", "at what was file")
# said: "is paused" was said and holds. late: a look has replaced the request
# of a move that no engine had begun. kills: of the service, still to come
World = namedtuple("World", "entry db lock service commands said late kills")

NO_MARKS = frozenset()
SYNCED = Database("old", False, None, None)
STARTS = {
    "syncing": (Entry("old", None, NO_MARKS), SYNCED),
    "paused": (Entry("old", "user", NO_MARKS), SYNCED),
    "local": (None, Database(None, False, None, None)),
    "rebuild killed": (Entry("old", None, frozenset({"killed"})),
                       SYNCED._replace(rebuilding=True)),
    "merge killed": (Entry("old", None, frozenset({"killed"})),
                     Database("graph", False, "graph", "graph")),
}
KINDS = "pause", "resume", "rebuild", "merge", "move", "add"
ENDED = "ended", "killed"

ACCEPTED = {
    "stopped by two kills": "A merge and then a resume are killed, the resume "
    "before it posts. The next resume, change or start of the service helps.",
    "add named another bucket": "remote-changed asks the user, as meant.",
    "late request for the look": "It replaced the request of a move that no "
    "engine had begun. remote-changed says so, and a repair cures it.",
}
# rule: what goes wrong without it, the start and the commands that show it
RULES = {
    "marks beside the pause":
        ("a pause is lost", "syncing", "pause rebuild"),
    "lock of the file": ("a change is lost", "syncing", "pause rebuild"),
    "look after a stop": ("stopped", "syncing", "rebuild"),
    "look after a pause": ("stopped", "syncing", "pause resume"),
    "found merge ends first": ("stopped", "local", "merge resume"),
    "engine reads the pause":
        ("syncs after 'is paused'", "syncing", "pause"),
    "engine reads merge_remote": ("syncs during a merge", "local", "merge"),
    "request names the checked bucket":
        ("moves where nobody asked", "syncing", "merge add"),
    "no merge under the lock":
        ("step during a merge", "local", "merge rebuild"),
    "no rebuild under the lock":
        ("step during a rebuild", "syncing", "rebuild move"),
    "same bucket under the lock":
        ("step on another bucket", "syncing", "move move"),
    "who gives up removes its mark": ("leaves its mark", "syncing", "rebuild"),
    "who looks again removes its mark":
        ("refuses because of its own mark", "syncing", "merge"),
    "pause reads again": ("untrue 'is paused'", "syncing", "pause resume"),
    "resume takes the lock":
        ("resume names an old merge", "merge killed", "resume resume"),
    "resume reads again":
        ("resume names an old merge", "merge killed", "resume resume"),
    "resume always posts": ("stopped", "local", "merge resume"),
}


def service_steps(w, without):
    """Yields the name of each step, the world after it, and a problem."""
    entry, db = w.entry, w.db
    if w.service is None:
        yield "the service starts", w._replace(
            service=Service(True, None, None)), None
        return
    looks, engine, bucket = w.service

    def now(looks, engine=None, **changes):
        return w._replace(service=Service(
            looks, engine, bucket if engine else None), **changes)

    if w.kills:
        yield "the service is killed", w._replace(
            service=None, kills=w.kills - 1,
            lock=None if w.lock == "engine" else w.lock), None
    if looks:
        want = wanted(entry)
        if engine is None:
            yield "the service looks", w._replace(service=Service(
                False, want and "waits", want)), None
        elif engine in ("stops", "leaves", "ends") or want == bucket:
            yield "the service finds its engine", now(False, engine), None
        elif engine == "waits":
            yield "the service ends the waiting engine", now(True), None
        else:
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
    elif engine == "reads":
        if db.merging and without != "engine reads merge_remote":
            first = without != "found merge ends first"
            yield "the engine lets go for a merge", now(
                looks, None if first else "ends", lock=None), None
        else:
            yield "the engine syncs", now(looks, "syncs"), (
                "syncs after 'is paused'" if w.said else
                "syncs during a merge" if db.merging else None)
    elif engine == "ends":
        yield "the engine has ended", now(looks), None
    elif engine == "syncs":
        if db.rebuilding:
            yield "the engine finishes the rebuild", w._replace(
                db=db._replace(rebuilding=False)), None
        elif db.request == bucket == entry.remote != db.remote:
            yield "the engine moves the graph", w._replace(
                db=db._replace(remote=bucket, request=None)), (
                "moves where nobody asked" if "add" in bucket else None)
        elif db.request and bucket == db.remote and \
                bucket in (db.request, entry.remote):
            yield "the engine repairs", w._replace(
                db=db._replace(request=None)), None


def wanted(entry):
    """The bucket that an engine should sync with, or None."""
    return entry and not entry.paused and not entry.marks and \
        entry.remote or None


def command_steps(w, i, kind, without):
    """The same for the command i."""
    entry, db, c = w.entry, w.db, w.commands[i]
    target = kind + str(i)
    free = None if w.lock == i else w.lock

    def go(at, what=c.what, was=c.was, file=None, **changes):
        new = Command(at, what, was, file)
        return w._replace(commands=w.commands[:i] + (new,)
                          + w.commands[i + 1:], **changes)

    def end(problem=None, **changes):
        return f"{kind} ends", go("ended", lock=free, **changes), problem

    def save(at, change, posts=True, **changes):
        """Changes the file, which the service watches, and posts."""
        if without == "lock of the file" and c.file is None:
            return f"{kind} reads the file", go(c.at, file=(entry,)), None
        old = c.file[0] if c.file else entry
        new = change(old or Entry(None, None, NO_MARKS))
        problem = "a change is lost" if old != entry else None
        if kind != "resume" and entry and entry.paused == "user" and \
                not new.paused:
            problem = "a pause is lost"
        service = w.service
        if service and (posts or new != entry):
            service = service._replace(looks=True)
        return f"{kind} saves, then {at}", go(
            at, entry=new, service=service, **changes), problem

    if c.at in ENDED:
        return
    if c.at != "start":
        # Where a resume that finishes a merge was killed is of interest.
        late = kind == "resume" and c.at == "clear" and c.what
        yield f"{kind} is killed", go("killed", late, None, lock=free), None
    if c.at == "wait":
        if w.lock is None:
            yield f"{kind} locks", go("locked", lock=i), None
        if kind in ("pause", "resume"):
            yield end()
        else:
            yield f"{kind} gives up", go("unmark"), None
    elif c.at == "done":
        yield end()

    elif kind == "pause":
        if c.at == "locked":
            true = bool(entry.paused)
            yield end("untrue 'is paused'" if not true and
                      without == "pause reads again" else None,
                      said=true)
        elif entry:
            yield save("wait", lambda e: e._replace(paused="user"))
        else:
            yield end()

    elif kind == "resume":
        if c.at == "start":
            at = "clear" if not db.merging else \
                "wait" if without != "resume takes the lock" else "name"
            yield "resume starts", go(at, db.merging), None
        elif c.at == "locked":
            what = c.what if without == "resume reads again" else db.merging
            yield "resume reads again", go("name" if what else "clear",
                                           what), None
        elif c.at == "name":
            name, new, problem = save(
                "forget", lambda e: e._replace(remote=c.what), False)
            yield name, new, problem or (
                "resume names an old merge" if db.merging != c.what else None)
        elif c.at == "forget":
            yield "resume deletes merge_remote", go(
                "clear", db=db._replace(merging=None)), None
        elif entry:
            yield save("done", lambda e: Entry(e.remote, None, NO_MARKS),
                       without != "resume always posts", said=False)
        else:
            yield end()

    elif kind == "add":
        if c.at == "name":
            yield save("done", lambda e: e._replace(remote=target))
        elif db.merging:
            yield end()
        else:
            yield "add starts", go("name", db=db if db.remote else Database(
                target, db.rebuilding, target, None)), None

    else:
        yield from recovery_steps(w, i, kind, without, go, end, save)


def recovery_steps(w, i, kind, without, go, end, save):
    """The same for a rebuild, a merge or a move."""
    entry, db, c = w.entry, w.db, w.commands[i]
    target = kind + str(i)
    names = db.remote, entry and entry.remote
    one = without == "marks beside the pause"
    if c.at == "start":
        pending = db.request and db.request == names[1] != db.remote
        if db.merging:
            yield end()
        elif kind == "rebuild":
            yield "rebuild checks", go("mark"), None
        elif entry and (entry.paused or entry.marks):
            yield end("refuses because of its own mark"
                      if i in entry.marks else None)
        elif db.rebuilding or pending or kind == "move" and not db.remote:
            yield end()
        else:
            look = db.remote and names[0] == names[1]
            yield f"{kind} checks", go("look" if look else "mark", None,
                                       names), None
    elif c.at == "look":
        checked = without != "request names the checked bucket"
        yield f"{kind} asks for the look", go(
            "mark", db=db._replace(
                request=c.was[0] if checked else entry.remote),
            late=w.late or db.request not in (None, db.remote)), None
    elif c.at == "mark":
        if not entry:
            yield f"{kind} sets no mark", go("wait"), None
        elif one:
            yield save("wait", lambda e: e._replace(
                paused=e.paused or "recovery"))
        else:
            yield save("wait", lambda e: e._replace(marks=e.marks | {i}))
    elif c.at == "locked":
        bad = [(rule, problem) for rule, problem, true in (
            ("no merge under the lock", "step during a merge", db.merging),
            ("no rebuild under the lock", "step during a rebuild",
             db.rebuilding and kind != "rebuild"),
            ("same bucket under the lock", "step on another bucket",
             kind != "rebuild" and names != c.was)) if true]
        if any(rule != without for rule, _ in bad):
            yield f"{kind} finds a change", go("unmark"), None
            return
        new = db._replace(rebuilding=True) if kind == "rebuild" else \
            db._replace(request=target) if kind == "move" else \
            Database(target, db.rebuilding, target, target)
        yield f"{kind} does its step", go(
            "fill" if kind == "rebuild" else "name", "done", db=new), (
            bad[0][1] if bad else None)
        if kind != "rebuild" and db.remote:
            yield f"{kind} has to look again", go("unmark", "again"), None
    elif c.at == "fill":
        yield "rebuild fills the tables", go(
            "unmark", db=db._replace(rebuilding=False)), None
    elif c.at == "name":
        yield save("forget" if kind == "merge" else "unmark",
                   lambda e: e._replace(remote=target))
    elif c.at == "forget":
        yield "merge deletes merge_remote", go(
            "unmark", db=db._replace(merging=None)), None
    elif c.at == "unmark":
        rule = {None: "who gives up removes its mark", "done": None,
                "again": "who looks again removes its mark"}[c.what]
        if not entry or without == rule is not None:
            yield f"{kind} goes on", go("left"), None
        elif one:
            yield save("left", lambda e: e._replace(paused=None))
        else:
            yield save("left", lambda e: e._replace(marks=e.marks - {i}))
    elif c.what == "again":
        yield f"{kind} starts again", go(
            "start", None, None, lock=None if w.lock == i else w.lock), None
    else:
        yield end("leaves its mark" if entry and i in entry.marks else None)


def at_rest(w):
    """What is wrong when no program has anything left to do."""
    want = wanted(w.entry)
    if not want or w.db.merging:
        return None
    if not w.service.engine:
        late = any(c.at == "killed" and c.what for c in w.commands)
        return "stopped by two kills" if late else "stopped"
    if want == w.db.remote:
        return None
    return "add named another bucket" if "add" in want else \
        "late request for the look" if w.late else "apart"


def explore(start, kinds, without=None):
    """Returns the number of states, and the steps to each problem."""
    entry, db = STARTS[start]
    first = World(entry, db, None, Service(True, None, None),
                  (Command("start", None, None, None),) * len(kinds),
                  bool(entry and entry.paused), False, 1)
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
