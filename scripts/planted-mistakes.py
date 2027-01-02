#!/usr/bin/env python3
"""Plants mistakes in the code and shows which tests catch each of them:

  scripts/planted-mistakes.py [--limit <seconds>] <mistakes> <tests>

<mistakes> is a file of blocks like this one:

  == times-never-move Nodal/GraphKit/Sources/GraphLogStore/ChangeApplier.swift
  new == old
  =>
  true

Each has a name of its own and a file, then text that stands there exactly once,
and what replaces it. Both are expressions of one type. In Swift, "=> statements"
in place of "=>" replaces whole statements, and nothing after it removes them (in
Haskell, use pure ()). Of a string or a pattern, only the whole can be replaced.
Lines after the first are indented as in the file.

All files are Swift in Nodal/GraphKit, or all are Haskell in cli. <tests> is the
filter of "swift test --filter", or the pattern of "graph-test -p".

All mistakes are compiled in at once. The first run has none of them and has to
pass, and each other run has one, with one of these results:

  caught           tests failed, which are listed. A crash, or the limit (300
                   seconds if not given), ends the others before they can tell.
  SURVIVED         it was reached, and all tests passed
  NOT REACHED      all tests passed, and none ran it, except perhaps in a
                   program that they start with an environment of its own
  doesn't compile  or another one in the same place doesn't

It works in a copy of the files as they are now, which it removes at the end,
also after Ctrl-C, SIGTERM and SIGHUP. It waits for its places in slot.py itself.
It needs a Mac, and to run outside a sandbox. The exit code is 0 if all were
caught, 1 if not, and 2 if it can't tell.
"""
import argparse
import os
import re
import shutil
import signal
import subprocess
import sys
import tempfile
import time
from pathlib import Path

ROOT = Path(__file__).resolve().parent.parent
SLOT = ROOT / 'scripts/slot.py'

# What each file gets, so that it can ask for the mistake of this run.
SWIFT = '''
import Foundation
private let plantedNow = ProcessInfo.processInfo.environment["PLANTED_MISTAKE"]
private let plantedReached = mkdir(ProcessInfo.processInfo.environment["PLANTED_REACHED"]!, 0o755)
private func planted(_ name: String) -> Bool { name == plantedNow && plantedReached < 1 }
'''
HASKELL_IMPORTS = ''.join(f'import qualified {module} as Planted\n' for module in (
    'Prelude', 'System.Directory', 'System.Environment', 'System.IO.Unsafe'))
HASKELL = '''
planted :: Planted.String -> Planted.Bool
planted name = Planted.unsafePerformIO do
  now <- Planted.lookupEnv "PLANTED_MISTAKE"
  if now Planted./= Planted.Just name then Planted.pure Planted.False else do
    Planted.getEnv "PLANTED_REACHED" Planted.>>= Planted.createDirectoryIfMissing Planted.False
    Planted.pure Planted.True
'''


def fail(why):
    print(why, file=sys.stderr)
    sys.exit(2)


def read_mistakes(path):
    """Gives {name: (file, old, new, whether they are statements)}."""
    mistakes = {}
    for block in re.split(r'^== ', path.read_text(), flags=re.M)[1:]:
        match = re.fullmatch(r'([\w-]+) (\S+)\n(.+?)\n=>( statements)?(?:\n(.*))?', block, re.S)
        if not match or match[1] in mistakes:
            fail(f'not a mistake with a new name: == {block}')
        name, file, old, statements, new = match.groups()
        mistakes[name] = (file, old.strip(), (new or '').strip(), bool(statements))
    return mistakes


def plant(text, is_swift, mistakes):
    """Gives the text with all mistakes, and [(first line, last line, their names)]."""
    places = {}
    for name, (_, old, *replacement) in mistakes.items():
        if text.count(old) != 1:
            fail(f'{name}: its text is {text.count(old)} times in the file')
        places.setdefault((text.index(old), old), []).append((name, *replacement))
    at = 0 if is_swift else re.search(r'^import ', text, re.M).start()
    out, spans = text[:at] + ('' if is_swift else HASKELL_IMPORTS), []
    for (start, old), group in sorted(places.items()):
        if start < at:
            fail(f'{group[0][0]}: its text overlaps that of another mistake')
        out += text[at:start]
        first, closing = out.count('\n') + 1, ''
        column = start - text.rfind('\n', 0, start)

        def put(code):  # moves its later lines as far as its first one
            return code.replace('\n', '\n' + ' ' * (len(out) - out.rfind('\n') - column))
        for name, new, statements in group:
            out += (f'if planted("{name}") {{ ' if statements else
                    f'(planted("{name}") ? (' if is_swift else f'(if planted "{name}" then (')
            out += put(new)
            out += ' } else { ' if statements else ') : (' if is_swift else ') else ('
            closing = (' }' if statements else '))') + closing
        out += put(old) + closing
        spans.append((first, out.count('\n') + 1, [name for name, *_ in group]))
        at = start + len(old)
    return out + text[at:] + (SWIFT if is_swift else HASKELL), spans


def stop(process):
    """Ends it and what it started. on-ram-disk.sh needs a while to remove its disk."""
    for number in signal.SIGTERM, signal.SIGKILL:
        try:
            os.killpg(process.pid, number)
            process.wait(60)
        except (ProcessLookupError, PermissionError, subprocess.TimeoutExpired):
            pass


def run(command, directory, limit=None, **environment):
    """Gives the exit code, None after the limit, and the output."""
    with tempfile.TemporaryFile('w+', errors='replace') as file:
        process = subprocess.Popen(
            command, cwd=directory, stdin=subprocess.DEVNULL, stdout=file,
            stderr=subprocess.STDOUT, env=os.environ | environment, start_new_session=True)
        try:
            code = process.wait(limit)
        except subprocess.TimeoutExpired:
            code = None
        finally:
            stop(process)
        file.seek(0)
        return code, re.sub(r'\x1b\[[0-9;]*m', '', file.read())


def build(mistakes, copy, directory, command):
    """Compiles the mistakes that can be compiled, and gives their names."""
    texts = {file: (copy / file).read_text() for file, *_ in mistakes.values()}
    while True:
        spans = {}
        for file, text in texts.items():
            here = {name: each for name, each in mistakes.items() if each[0] == file}
            planted, spans[file] = plant(text, file.endswith('.swift'), here)
            (copy / file).write_text(planted)
        code, output = run([SLOT, 'build', *command], directory)
        if code == 0:
            return list(mistakes)
        bad = {name: error
               for *places, error in re.findall(
                   # xcodebuild and newer versions of Swift name the place last
                   r'(?:error: *(\S+\.swift):(\d+):\d+:?'
                   r'|(\S+\.(?:swift|hs)):\(?(\d+)[:,].*?error:)'
                   r' *(.*(?:\n.*){3})', output)
               for path, line in [[place for place in places if place]]
               for file in texts if path.endswith(file)
               for first, last, names in spans[file] if first <= int(line) <= last
               for name in names}
        if not bad:
            fail(output[-6000:] + '\nthe build failed, and not at a mistake')
        for name, error in bad.items():
            print(f"{name}: doesn't compile: {error}", flush=True)
        mistakes = {name: each for name, each in mistakes.items() if name not in bad}


def try_each(names, test, directory, top, limit):
    """Prints what the tests say without a mistake and with each. Gives how many they catch."""
    caught = 0
    for name in ['', *names]:
        reached, began = top / f'reached-{name}', time.monotonic()
        code, output = run(
            [ROOT / 'scripts/on-ram-disk.sh', *test], directory, limit, PLANTED_MISTAKE=name,
            PLANTED_REACHED=str(reached), XDG_DATA_HOME=str(top / 'data'))
        took = f'{time.monotonic() - began:.0f} s'
        if not name:
            count = sum(map(int, re.findall(
                r'(?:All|Test run with) (\d+) tests?.* passed', output)))
            if code != 0 or not count:
                fail(f'{output[-6000:]}\nwithout a mistake, no tests ran or not all passed')
            print(f'without a mistake: {count} tests passed, {took}', flush=True)
        elif code == 0:
            result = 'SURVIVED' if reached.exists() else 'NOT REACHED'
            print(f'{name}: {result}, {took}', flush=True)
        else:
            caught += 1
            failed = [''.join(names) for names in re.findall(
                r'^\S+ +Test (?!run with)(.+?) failed after|^ +(\S.*?): +FAIL', output, re.M)]
            how = 'over the limit' if code is None else f'exit {code}'
            print(f'{name}: caught, {how}, {len(failed)} failed, {took}',
                  *(failed or output.splitlines()[-5:]), sep='\n    ', flush=True)
    return caught


def main():
    parser = argparse.ArgumentParser(
        description=__doc__, formatter_class=argparse.RawDescriptionHelpFormatter)
    parser.add_argument('--limit', type=int, default=300)
    parser.add_argument('mistakes', type=Path)
    parser.add_argument('tests')
    options = parser.parse_args()
    mistakes = read_mistakes(options.mistakes)
    files = ' '.join(file for file, *_ in mistakes.values())
    is_swift = re.fullmatch(r'(Nodal/GraphKit/\S+\.swift ?)+', files)
    if not is_swift and not re.fullmatch(r'(cli/\S+\.hs ?)+', files):
        fail('the files have to be all Swift in Nodal/GraphKit, or all Haskell in cli')

    def end(*_):
        for each in signals:
            signal.signal(each, signal.SIG_IGN)
        fail('stopped')
    signals = signal.SIGINT, signal.SIGTERM, signal.SIGHUP
    for each in signals:
        signal.signal(each, end)

    with tempfile.TemporaryDirectory(prefix='planted-mistakes-') as top:
        top = Path(top).resolve()
        copy = top / 'copy'
        shutil.copytree(ROOT, copy, symlinks=True, ignore=shutil.ignore_patterns(
            '.git', '.jj', 'tmp', 'local', '.build', '.stack-work', 'node_modules', 'DerivedData'))
        if is_swift:
            directory, command = copy / 'Nodal/GraphKit', 'swift build --build-tests'
            test = ['swift', 'test', '--skip-build', '--filter', options.tests]
        else:
            directory, command = copy / 'cli', 'stack build --test --no-run-tests --fast'
            program = '"$(stack path --dist-dir)/build/graph-test/graph-test" -p "$0"'
            test = ['stack', 'exec', '--', 'sh', '-c', program, options.tests]
        names = build(mistakes, copy, directory, command.split())
        # One place for all runs, so that waiting for it doesn't count for the limit.
        place = subprocess.Popen([SLOT, 'suite', 'sh', '-c', 'echo; read -r _'],
                                 stdin=subprocess.PIPE, stdout=subprocess.PIPE,
                                 start_new_session=True)
        try:
            place.stdout.readline()
            caught = try_each(names, test, directory, top, options.limit)
        finally:
            stop(place)
    print(f'{caught} of {len(mistakes)} caught')
    return caught < len(mistakes)


if __name__ == '__main__':
    sys.exit(main())
