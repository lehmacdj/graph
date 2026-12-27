#!/usr/bin/env python3
"""One directory on one device: its graph is synced, moved, merged and joined,
while programs are killed, the power fails, and backups are put back.

The rules are those of docs/storage-sync-next/rebuilding-and-recovery.md
(Merging graphs, Moving a graph, New devices) and of commands-and-configuration
(Sync configuration). A place is a graph with a bucket. The configuration entry
names the place that the directory syncs with, and the database records its
own. While they differ, the engine makes no request and says so.

A move and a merge write only the entry: the new place, and its origin. That is
the place and the device id of the database, whether it is a move or a merge,
and the place that it leads to. Whoever starts an engine first holds the file's
lock and reads the entry. If the origin names this database, it takes that to
the new place, in one transaction, which is flushed. This marks every change as
not sent and asks for the repair. A merge also gives a new device id, so it
works for a graph that is local, retired, or stopped because another copy was
added first. Then the origin is removed, also if it names another database or
has led there already. The engine starts after that, also if the file can't be
written.

The user can run a move or a merge (two with RECOVERIES=2 in the environment),
add the graph, ask for a repair, pause and resume, make one edit, mistype the
bucket in the entry by hand, and move the directory away and join a graph in
its place. The file's lock doesn't stop an editor, so a mistyped entry stops a
step only if it was there when the step began. They back up the database at any
moment, put it back at any later one, and then can put back the directory that
was there before. A command can
be killed between any two steps. After a power failure, each of the two files
is as it was last flushed, or newer. An engine can go on with the entry that it
read when it started.

This visits every state. It fails if
- a graph syncs, without a message, with a place that its directory has left
- the database goes to a place that the entry no longer names, or that no
  command was to go to
- a change counts as sent that the bucket lacks
- a message names only a merge or a move back to a place that was left
- a message names a command that refuses
- the user corrects a mistyped entry, resumes the graph and does what the
  messages say, and yet it doesn't sync in the end, or a change that it holds
  isn't in the bucket
- a move, a merge or a join that was interrupted needs more than resume, the
  engine, or for a join the same command again

If the directory holds another graph than the entry names, `add` asks whether
it shall sync as a graph of its own, or it refuses. Both are run.

Not modelled: several commands at once (test_recovery_marks.py), what the look
at the old bucket finds, and other devices.
"""
import os
import unittest
from collections import deque, namedtuple

S1, S2, T1, T2, U1 = ("S", 1), ("S", 2), ("T", 1), ("T", 2), ("U", 1)
LOCAL = ("S", None)
# Where the user takes a graph, always onwards
NEXT = {LOCAL: (T1,), S1: (S2, T1), S2: (T1,), T1: (T2, U1), T2: (U1,), U1: ()}
ORDER = [LOCAL, S1, S2, T1, T2, U1]

# origin: an Origin or None
Entry = namedtuple("Entry", "place paused marked origin")
# place, device: of the database. kind: "move" or "merge"
Origin = namedtuple("Origin", "place device kind to")
# state: None, "retired", "taken" (another copy was added first) or "joining".
Database = namedtuple("Database", "place state knows unsent repair device")
# seen: the places and the origin that a question named
Command = namedtuple("Command", "kind place step seen", defaults=(None,))
# old_*: what a power failure can bring back. engine: the entry's place and
# origin when it started. newest: the last place that the directory reached.
# plain: "kept" once the user kept a graph against advice, otherwise whether
# no backup was put back and the directory wasn't moved away.
# typo: the right place, once the entry was mistyped
World = namedtuple("World", "entry old_entry db old_db engine command saved "
                            "buckets newest plain left edits pauses away typo")

A, B = frozenset("a"), frozenset("b")
NONE = frozenset()
# The number of the mistyped bucket
TYPO = 9
BUCKETS = ((S1, NONE), (S2, NONE), (T1, frozenset("t")), (T2, NONE),
           (U1, frozenset("u")))
STARTS = {
    "synced": (Entry(S1, False, False, None),
               Database(S1, None, A, A, False, 1)),
    "local": (None, Database(LOCAL, None, A, A, False, 1)),
    "retired": (Entry(S1, False, False, None),
                Database(S1, "retired", A, A, False, 1)),
    "taken": (Entry(S1, False, False, None),
              Database(S1, "taken", A, A, True, 1)),
}
LEFT = "syncs with a place that was left"
BACK = "a message names the way back"
# What goes wrong without a rule, and the start that shows it
RULES = {
    "the entry names the graph": (LEFT, "synced"),
    "an origin names where it leads":
        ("goes where no command was to go", "synced"),
    "a start holds the file's lock":
        ("goes where the entry doesn't name", "synced"),
    "the start flushes the entry": (BACK, "synced"),
    "join writes the entry first": (BACK, "synced"),
    "join flushes the entry": (BACK, "synced"),
    "a merge is named for what can't move":
        ("a message names what refuses", "local"),
    "a message names both ways out": (BACK, "synced"),
    "add looks again after its question":
        ("add keeps a graph that its question didn't name", "synced"),
}
WAITS = "nothing is sent before the repair has marked what is missing"
# Nothing goes wrong without one of these
CHANGES = ("a start removes the origin", "add asks", WAITS,
           "a new place marks all as not sent")
# What happens at most once, besides kills, power failures and backups
EVENTS = "edit", "pause", "away", "typo"


def content(w, place):
    return dict(w.buckets)[place]


def filled(w, place, changes):
    return tuple((p, c | changes if p == place else c) for p, c in w.buckets)


def same(a, b, without):
    if "the entry names the graph" in without:
        return a[1] == b[1]
    return a == b


def flushed(w, **changes):
    """The database after a transaction that is flushed"""
    db = w.db._replace(**changes) if w.db else Database(**changes)
    return dict(db=db, old_db=db)


def named(w):
    """What the question of `add` names"""
    return w.db and w.db.place, w.entry and (w.entry.place, w.entry.origin)


def put_back(w):
    return w._replace(
        saved=w.plain is True and w.db, db=w.saved, old_db=w.saved,
        plain=w.plain == "kept" and "kept")


def user_steps(w, without):
    """What the user decides"""
    entry, db = w.entry, w.db
    if w.command:
        if w.command.kind == "keep" and w.saved and w.engine is None:
            yield "put the backup back", put_back(w)
        return
    if entry and w.typo is None:
        yield "mistype the bucket in the entry", w._replace(
            typo=entry.place, entry=entry._replace(
                place=(entry.place[0], TYPO)))
    if entry and entry.place[1] == TYPO:
        yield "correct the entry", w._replace(
            entry=entry._replace(place=w.typo))
    if file_is_locked(w, without):
        # What follows changes the file, or waits for nobody
        entry = None
    ready = not entry or not (entry.paused or entry.marked)
    if db and w.left and ready and (entry or not w.entry) and \
            db.state != "joining" and (
            not entry or same(entry.place, db.place, without)) and not (
            entry and entry.origin):
        for place in NEXT[db.place]:
            kind = "move" if place[0] == db.place[0] else "merge"
            if not refuses(w, kind):
                yield f"{kind} to {place}", w._replace(
                    command=Command(kind, place, 0), left=w.left - 1)
    if db and not w.entry:
        yield "add", w._replace(command=Command("add", S1, 0))
    if db and entry and not db.repair and db.state is None and \
            entry.place == db.place:
        yield "ask for a repair", w._replace(**flushed(w, repair=True))
    if "add asks" not in without and db and entry and \
            db.state != "joining" and not same(
                entry.place, db.place, without) and not (
                db.place == LOCAL and entry.origin):
        yield "add asks, and the answer is yes", w._replace(
            command=Command("keep", None, 0, named(w)))
    if db and w.edits and db.state != "joining":
        yield "edit", w._replace(edits=0, **flushed(
            w, knows=db.knows | B, unsent=db.unsent | B))
    if entry and (entry.paused or entry.marked):
        yield "resume", w._replace(entry=entry._replace(
            paused=False, marked=False))
    if entry and not entry.paused and w.pauses:
        yield "pause", w._replace(entry=entry._replace(paused=True), pauses=0)
    if db and w.saved is None:
        yield "back up", w._replace(saved=db)
    if w.saved and w.engine is None:
        yield "put the backup back", put_back(w)
    if db and w.away and w.engine is None:
        yield "move the directory away", w._replace(
            db=None, old_db=None, away=0,
            plain=w.plain == "kept" and "kept")
    if not db:
        for place in {T1, U1} if ORDER.index(w.newest) < 4 else {U1}:
            yield f"join {place}", w._replace(
                command=Command("join", place, 0))


def called_for(place, origin, db, without):
    """"move" or "merge" if an entry with this origin asks the database for
    one, and None if it is of no use"""
    if (origin.place, origin.device) != (db.place, db.device) or \
            origin.kind == "move" and origin.to == db.place:
        return None
    if place != origin.to and "an origin names where it leads" not in without:
        return None
    return origin.kind


def refuses(w, kind):
    if kind == "move":
        return w.db.place == LOCAL or w.db.state is not None
    return kind == "merge" and w.db.state == "joining"


def command_steps(w, without):
    """The next step of the command that runs"""
    entry, db, c = w.entry, w.db, w.command
    if file_is_locked(w, without):
        return
    done = dict(command=None)
    after = dict(command=c._replace(step=c.step + 1))
    if c.kind in ("move", "merge"):
        if c.step == 0:
            yield "a mark", w._replace(**after, entry=entry and
                                       entry._replace(marked=True))
        elif c.step == 1 and w.engine is None:
            yield "the entry", w._replace(**after, entry=Entry(
                c.place, bool(entry and entry.paused), True,
                Origin(db.place, db.device, c.kind, c.place)))
        elif c.step == 2:
            yield "the mark is gone", w._replace(
                **done, entry=w.entry._replace(marked=False))
    elif c.kind == "join":
        first = "join writes the entry first" not in without
        if c.step == (0 if first else 1):
            new = Entry(c.place, False, False, None)
            old = {} if "join flushes the entry" in without else {
                "old_entry": new}
            yield "join writes the entry", w._replace(
                newest=c.place, entry=new, **old, **(after if first else done))
        else:
            made = {} if db else flushed(
                w, place=c.place, state="joining", knows=NONE, unsent=NONE,
                repair=False, device=0)
            yield "join creates the graph", w._replace(
                **made, **(done if first else after))
    elif c.kind == "keep" and c.seen not in (None, named(w)) and \
            "add looks again after its question" not in without:
        yield "add finds a change", w._replace(**done)
    elif c.kind == "keep" and db.place == LOCAL:
        yield "add makes the graph synced", w._replace(
            command=c._replace(seen=None), plain="kept", **flushed(
            w, place=S1, repair=True, unsent=db.knows, device=2,
            state="taken" if content(w, S1) else None))
    elif c.kind == "keep":
        yield "the entry names this graph", w._replace(
            **done, plain="kept", newest=db.place,
            entry=entry._replace(place=db.place, origin=None))
    elif c.kind == "add":
        if db.place == LOCAL:
            yield "add makes the graph synced", w._replace(
                newest=max(w.newest, S1, key=ORDER.index), **flushed(
                    w, place=S1, repair=True, unsent=db.knows, device=2,
                    state="taken" if content(w, S1) else None))
        else:
            yield "add writes the entry", w._replace(
                **done, entry=Entry(db.place, False, False, None))


def file_is_locked(w, without):
    """Whether a start holds the file's lock, from reading the entry until the
    origin is removed"""
    return w.engine and w.engine[0] != "runs" and \
        "a start holds the file's lock" not in without


def engine_steps(w, without):
    """The start of an engine, and the engine"""
    entry, db = w.entry, w.db
    if w.engine is None:
        busy = w.command and (w.command.kind not in ("move", "merge")
                              or w.command.step > 1)
        if entry and db and not busy and not (entry.paused or entry.marked):
            yield "a start", w._replace(engine=(
                "reads", entry) if entry.origin else ("runs", entry.place))
        return
    yield "the engine stops", w._replace(engine=None)
    at, read = w.engine
    if at == "reads":
        kind = called_for(read.place, read.origin, db, without)
        if kind:
            old = {} if "the start flushes the entry" in without else {
                "old_entry": entry}
            yield "the start takes the graph there", w._replace(
                **old, newest=read.place, engine=("removes", read), **flushed(
                    w, place=read.place, repair=True, unsent=db.unsent
                    if "a new place marks all as not sent" in without
                    else db.knows,
                    state=None if kind == "merge" else db.state,
                    device=db.device + (kind == "merge")))
        else:
            yield "the start finds an old origin", w._replace(
                engine=("removes", read))
        return
    if at == "removes":
        runs = "runs", read.place
        if "a start removes the origin" not in without:
            yield "the start removes the origin", w._replace(
                entry=read._replace(origin=None), engine=runs)
        yield "the start can't write the file", w._replace(engine=runs)
        return
    place = read
    if not same(place, db.place, without) or db.place == LOCAL:
        return
    there = content(w, db.place)
    if db.state == "joining":
        yield "the engine has read the history", w._replace(
            db=db._replace(state=None, knows=there))
    elif db.state is None:
        if db.repair:
            yield "the engine repairs", w._replace(db=db._replace(
                knows=db.knows | there, unsent=db.knows - there,
                repair=False))
        if db.unsent and (not db.repair or WAITS in without):
            yield "the engine sends", w._replace(
                buckets=filled(w, db.place, db.unsent),
                db=db._replace(unsent=NONE))


def failures(w):
    """Kills, and power failures"""
    if w.command:
        yield "the command is killed", w._replace(command=None)
    if (w.entry, w.db) != (w.old_entry, w.old_db):
        for entry in {w.entry, w.old_entry}:
            for db in {w.db, w.old_db}:
                yield "the power fails", w._replace(
                    entry=entry, old_entry=entry, db=db, old_db=db,
                    engine=None, command=None)


def flush(w):
    """Some time later, both files are on stable storage"""
    if w.entry != w.old_entry:
        yield "the entry is flushed", w._replace(old_entry=w.entry)
    if w.db != w.old_db:
        yield "the database is flushed", w._replace(old_db=w.db)


def advice(w, without=()):
    """The command that the message names, or None if there is none to give"""
    entry, db = w.entry, w.db
    if not db:
        return entry and ("join", entry.place)
    if not entry:
        return None if db.place == LOCAL else ("add", None)
    if same(entry.place, db.place, without) and db.place != LOCAL:
        return {"retired": ("rejoin", None),
                "taken": ("merge", entry.place)}.get(db.state)
    if db.state == "joining":
        return "replace", entry.place
    moves = db.place[0] == entry.place[0]
    if "a merge is named for what can't move" not in without:
        moves = moves and db.place != LOCAL and db.state is None
    return "move" if moves else "merge", entry.place


def behind(a, b):
    return ORDER.index(a) < ORDER.index(b)


def db_bucket(w):
    return w.db and w.db.place[1]


def problem(name, w, new, without):
    """What is wrong with a step"""
    if name == "the start takes the graph there" and \
            new.db.place != new.entry.place and new.entry.place[1] != TYPO:
        return "goes where the entry doesn't name"
    if db_bucket(new) == TYPO and name != "add makes the graph synced":
        return "goes where no command was to go"
    if name in ("the engine sends", "the engine repairs") and \
            w.entry and w.engine[1] == w.entry.place and \
            behind(w.db.place, w.newest):
        return "syncs with a place that was left"
    if name == "the entry names this graph" and w.command.seen and \
            w.command.seen[0] != new.db.place:
        return "add keeps a graph that its question didn't name"
    db = new.db
    if db and db.place != LOCAL and (
            not db.repair or WAITS in without) and db.state is None and \
            not db.knows - db.unsent <= content(new, db.place):
        return "a change counts as sent that the bucket lacks"
    return None


def quiet(w):
    """The same for everything that follows from here without a failure"""
    return w._replace(old_entry=w.entry, old_db=w.db, saved=None, left=0,
                      edits=0, pauses=0, away=0, typo=None)


def outcome(w, without, memo):
    """Lets the command end, resumes the graph, and does what the messages
    say. Returns a problem or None, and the commands that they named."""
    if w.entry and w.entry.place[1] == TYPO:
        w = w._replace(entry=w.entry._replace(place=w.typo))
    w = quiet(w)._replace(engine=None)
    if w not in memo:
        memo[w] = follow(w, without)
    return memo[w]


def follow(w, without):
    told = []
    for _ in range(60):
        entry, db = w.entry, w.db
        if w.command:
            w = next(command_steps(w, without))[1]
            continue
        if entry and (entry.paused or entry.marked):
            w = w._replace(entry=entry._replace(paused=False, marked=False))
        steps = [new for name, new in engine_steps(w, without)
                 if name != "the engine stops"]
        if steps:
            w = quiet(steps[0])
            continue
        w = w._replace(engine=None)
        what = advice(w, without)
        if what is None:
            if db and entry and db.knows - content(w, db.place):
                return "a change isn't in the bucket", told
            return None, told
        kind, place = what
        told.append(kind)
        if kind in ("move", "merge") and w.db.place != LOCAL and \
                behind(place, w.db.place):
            # Only a user who kept the graph of a backup is asked to choose
            if w.plain != "kept" or \
                    "a message names both ways out" in without:
                return BACK, told
            w = w._replace(command=Command("keep", None, 0, named(w)))
            continue
        if refuses(w, kind):
            return "a message names what refuses", told
        if kind == "rejoin":
            w = w._replace(db=db._replace(state=None, repair=True))
        elif kind == "replace":
            w = w._replace(db=None, command=Command("join", place, 0))
        else:
            w = w._replace(command=Command(kind, place or S1, 0))
    return "it never ends", told


def explore(start, without=(), left=1, until=None, events=EVENTS):
    """Returns the number of states, and the steps to each problem. Ends
    early when it has found the problem `until`."""
    entry, db = STARTS[start]
    buckets = tuple((p, c | A if start == "retired" and p == S1 else
                     c | {"c"} if start == "taken" and p == S1 else c)
                    for p, c in BUCKETS)
    first = World(entry, entry, db, db, None, None, None, buckets, db.place,
                  True, left, "edit" in events, "pause" in events,
                  "away" in events, None if "typo" in events else False)
    came, found, todo, memo = {first: None}, {}, deque([first]), {}

    def path(w, *names):
        while came[w]:
            w, name = came[w]
            names = (name,) + names
        return names

    while todo and until not in found:
        w = todo.popleft()
        wrong, named = outcome(w, without, memo)
        if not wrong and w.plain is True and w.db and w.entry:
            usual = {"retired": {"rejoin"}, "taken": {"merge"}}
            # An origin goes when the entry is mistyped
            if not w.typo and \
                    set(named) - usual.get(w.db.state, set()):
                wrong = "it needs another command"
        if wrong and wrong not in found:
            found[wrong] = path(w) + tuple(f"message: {n}" for n in named)
        for steps in (user_steps(w, without), failures(w), flush(w),
                      command_steps(w, without) if w.command else (),
                      engine_steps(w, without)):
            for name, new in steps:
                wrong = problem(name, w, new, without)
                if wrong:
                    if wrong not in found:
                        found[wrong] = path(w, name)
                    continue
                if new not in came:
                    came[new] = w, name
                    todo.append(new)
    return len(came), found


# Together, everything takes hours
TOGETHER = ("edit", "away"), ("pause",), ("typo",)


class Places(unittest.TestCase):
    def test_nothing_goes_wrong(self):
        left = int(os.environ.get("RECOVERIES", 1))
        for start in STARTS:
            for events in TOGETHER:
                with self.subTest(start=start, events=events):
                    self.assertEqual({}, explore(
                        start, left=left, events=events)[1])

    def test_what_makes_nothing_worse(self):
        for change in CHANGES:
            with self.subTest(change):
                self.assertEqual({}, explore(
                    "synced", (change,), events=("away",))[1])

    def test_a_repair_marks_or_a_new_place_does(self):
        self.assertIn("a change counts as sent that the bucket lacks", explore(
            "synced", CHANGES[2:], events=("away",))[1])

    def test_each_rule_is_needed(self):
        for rule, (problem, start) in RULES.items():
            events = ("typo",) if "origin" in rule else ("away",)
            with self.subTest(rule):
                self.assertIn(problem, explore(
                    start, (rule,), until=problem, events=events)[1])


if __name__ == "__main__":
    unittest.main()
