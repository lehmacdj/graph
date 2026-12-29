#!/usr/bin/env python3
"""Runs a command in one of the few places for heavy work on this machine:

    scripts/slot.py build <command> [args...]   3 places: compiling
    scripts/slot.py suite <command> [args...]   2 places: whole test suites,
                                                and timings
    scripts/slot.py first <command> [args...]   1 more, for one urgent suite

All clones and workspaces of a user share the places. Waits until one is free,
first come, first served, and then becomes the command, whose exit code it so
has. A place is free again when the command and all that it started have ended,
also after a crash. Never use it inside itself: the inner one could wait for
the place of the outer one.
"""
import fcntl
import os
import sys
import time

PLACES = {'build': 3, 'suite': 2, 'first': 1}
DIR = os.path.expanduser('~/.cache/graph-slots')

if len(sys.argv) < 3 or sys.argv[1] not in PLACES:
    sys.exit(__doc__)
kind, command = sys.argv[1], sys.argv[2:]
os.makedirs(DIR, exist_ok=True)
files = [os.open(f'{DIR}/{kind}-{i}', os.O_RDWR | os.O_CREAT, 0o644) for i in range(PLACES[kind])]
# Only the one whose turn it is looks for a free place. The others wait in line
# for the turn, which the system passes on in the order of their arrival.
turn = os.open(f'{DIR}/{kind}-turn', os.O_RDWR | os.O_CREAT, 0o644)
print(f'slot.py: in line for a place ({kind})', file=sys.stderr, flush=True)
fcntl.flock(turn, fcntl.LOCK_EX)
waited = 0
while True:
    for f in files:
        try:
            fcntl.flock(f, fcntl.LOCK_EX | fcntl.LOCK_NB)
        except BlockingIOError:
            continue
        os.ftruncate(f, 0)
        os.write(f, f'{os.getpid()} {os.getcwd()} {" ".join(command)}\n'.encode())
        for other in files:
            if other != f:
                os.close(other)
        os.set_inheritable(f, True)
        os.close(turn)
        os.execvp(command[0], command)
    if waited % 300 == 0:
        print(f'slot.py: waiting for a free place ({kind})', file=sys.stderr, flush=True)
    time.sleep(3)
    waited += 3
