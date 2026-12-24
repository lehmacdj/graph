#!/usr/bin/env python3
"""A request to retire a device ends with the command that asked for it.

The rules are those of docs/storage-sync-next/retiring-pausing-and-rejoining.md
(Requests end with their command). A command writes the time into the
database, renews it while it waits, and deletes it when it stops waiting. The
engine carries the request out if the time is at most a minute from the clock.
It checks that, sends the write of the status, and may try again if no answer
comes.

One step of time is 30 seconds. Programs stop at any step. The computer sleeps
at any step, and everything goes on after a long time. The user sets the clock
once. There can be a second command, for the same device.

This visits every state. It fails if
- the status write is sent long after all commands have ended (2.5 minutes)
- a command says that the device isn't retired, and its request retires it, or
  has retired it already
- a command waits, an engine runs, and yet no steps lead to an answer

Options
  again    the engine checks the request before each attempt of the write. Off:
           only before the first
  marks    the engine notes in the database that it begins to write, and a
           command that stops waiting then says that it can't tell. Off: it
           says that the device isn't retired
  only     renewing never writes a request that is gone. Off: it does
  gap      time can pass between the check and the write that follows it
           at once
  back     the user can set the clock back while no engine looks at the request
"""
import unittest
from collections import deque, namedtuple

LONG = 5
LIMIT = 2
# says: what a command has said. since: the time since it said that, or since
# it was killed.
Command = namedtuple("Command", "says since")
# age: of the request by the clock, None without one. engine: idle, checked
# (about to send) or sent (no answer yet). begun: the note of the engine.
World = namedtuple("World", "commands age engine begun retired known clocks "
                   "running")
WAITS = Command(None, None)
START = World((WAITS,), 0, "idle", False, False, False, 1, True)


def older(n, by):
    return None if n is None else max(-LONG, min(LONG, n + by))


def steps(w, again=True, marks=True, only=True, back=False,
          gap=False, commands=1):
    """Yields the name of each step, whether it is a fault, and the world."""
    def passes(by):
        return w._replace(age=older(w.age, by), commands=tuple(
            c._replace(since=older(c.since, by)) for c in w.commands))

    waiting = [i for i, c in enumerate(w.commands) if c == WAITS]
    # Whoever waits renews the time before the next step of it.
    if gap or w.engine != "checked":
        if not waiting or w.age is None or w.age <= 0:
            yield "30 seconds pass", True, passes(1)
        yield "the computer sleeps", True, passes(LONG)
    if w.clocks and w.age is not None:
        for by in range(-LONG, LONG + 1):
            if by and (back or by > 0):
                yield "the clock is set by %d" % by, True, w._replace(
                    clocks=w.clocks - 1, age=older(w.age, by))
    if len(w.commands) < commands and not w.known:
        yield "a second command asks", True, w._replace(
            commands=w.commands + (WAITS,), age=0)
    for i in waiting:
        def ends(says, **changes):
            new = list(w.commands)
            new[i] = Command(says, 0)
            return w._replace(commands=tuple(new), **changes)
        name = "command %d " % i
        if w.known:
            yield name + "says retired", False, ends("retired")
            continue
        yield name + "is killed", True, ends("killed")
        if w.age is None:
            if w.begun and marks:
                yield name + "can't tell", False, ends("unknown")
            else:
                yield name + "finds it gone", False, ends("not retired")
        else:
            yield name + "renews", False, w._replace(age=0)
            yield name + "takes it back", True, ends(
                "unknown" if w.begun and marks else "not retired", age=None)
        if not only and w.age is None:
            yield name + "renews what is gone", False, w._replace(age=0)
    # The engine
    if w.running:
        yield "the engine stops", True, w._replace(
            running=False, engine="idle")
    else:
        yield "an engine starts", False, w._replace(running=True)
        return
    if w.known:
        return
    good = w.age is not None and abs(w.age) <= LIMIT
    if w.engine == "idle":
        if w.retired:
            yield "the engine reads that it is retired", False, w._replace(
                known=True, age=None, begun=False)
        elif w.begun:
            yield "the engine reads that it isn't", False, w._replace(
                begun=False)
        elif good:
            yield "the engine checks", False, w._replace(
                engine="checked", begun=True)
        elif w.age is not None:
            yield "the engine deletes it", False, w._replace(age=None)
    elif w.engine == "checked":
        yield "the write is sent", False, w._replace(
            engine="sent", retired=True)
        yield "the write fails", True, w._replace(engine="failed")
    elif w.engine == "sent":
        yield "the answer comes", False, w._replace(
            engine="idle", known=True, age=None, begun=False)
        yield "the answer is lost", True, w._replace(engine="idle")
    elif w.engine == "failed":
        yield "the engine tries again", False, w._replace(
            engine="idle" if again else "retries")
    elif w.engine == "retries":
        yield "the write is sent", False, w._replace(
            engine="sent", retired=True)


def problem(name, w, new):
    if name == "the write is sent" and all(
            c.since == LONG for c in w.commands):
        return "retired long after"
    if new.retired and any(c.says == "not retired" for c in new.commands):
        # A second command may have wanted it.
        if all(c.says == "not retired" for c in new.commands):
            return "says that it isn't retired"
    return None


def explore(**options):
    """Returns the number of states, and a problem with its steps or None."""
    came, back, todo = {START: None}, {}, deque([START])

    def way(w):
        names = []
        while came[w]:
            w, name = came[w]
            names.append(name)
        return names[::-1]

    while todo:
        w = todo.popleft()
        for name, fault, new in steps(w, **options):
            why = problem(name, w, new)
            if why:
                return len(came), (why, way(w) + [name])
            if not fault:
                back.setdefault(new, []).append(w)
            if new not in came:
                came[new] = w, name
                todo.append(new)
    good = [w for w in came if WAITS not in w.commands]
    seen = set(good)
    while good:
        for w in back.get(good.pop(), ()):
            if w not in seen:
                seen.add(w)
                good.append(w)
    stuck = next((w for w in came if w not in seen), None)
    return len(came), stuck and ("stuck", way(stuck))


class Requests(unittest.TestCase):
    def test_no_request_outlives_its_command(self):
        for commands in 1, 2:
            with self.subTest(commands=commands):
                self.assertIsNone(explore(commands=commands)[1])

    def test_controls(self):
        late = "retired long after"
        for why, options in (
                (late, dict(again=False)), (late, dict(back=True)),
                (late, dict(gap=True)),
                ("says that it isn't retired", dict(marks=False))):
            with self.subTest(options):
                self.assertEqual(why, explore(**options)[1][0])

    def test_renewing_what_is_gone(self):
        # It does no harm here, since a command first looks for the outcome.
        self.assertIsNone(explore(only=False, commands=2)[1])


if __name__ == "__main__":
    unittest.main()
