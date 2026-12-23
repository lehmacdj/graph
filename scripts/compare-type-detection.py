#!/usr/bin/env python3
"""Compare two ways to find the media type of a graph's data files.

The old way is data-to-actual-extension.py's. The new one is the way of
docs/storage-sync-next/imports-types-and-migration.md, "How a type is found".
This prints only how many files each pair of types that differ has: no names, no
content. It only reads the graph. (Never run data-to-actual-extension.py itself
for that: it changes the graph, also with --dry-run.)
"""

import argparse
import collections
import concurrent.futures
import contextlib
import importlib.util
import io
import os
import pathlib
import re
import stat
import subprocess
import sys

DATA_FILE = re.compile(r'[0-9A-Za-z]{12}\.(?!json$|meta\.json|json\.unparsable)[^/]+')
URL = re.compile(r'[A-Za-z][A-Za-z0-9+.-]*://\S+')
UNSPECIFIC = {'text/plain', 'application/octet-stream', 'inode/x-empty'}
# a file in iCloud Drive whose content isn't on this Mac: reading it would
# download it
SF_DATALESS = 0x40000000


def load_old_detection():
    # only its functions are loaded: what changes the graph runs only when the
    # script itself is started
    sys.dont_write_bytecode = True
    path = pathlib.Path(__file__).with_name('data-to-actual-extension.py')
    spec = importlib.util.spec_from_file_location('old_detection', path)
    module = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(module)
    return module


def new_type(path):
    answer = subprocess.run(
        ['file', '--brief', '--mime-type', '--', path],
        capture_output=True, text=True, check=True,
    ).stdout.strip()
    if answer not in UNSPECIFIC:
        return answer
    try:
        text = pathlib.Path(path).read_bytes().decode('utf8')
    except UnicodeDecodeError:
        return answer
    if '\0' in text:
        return answer
    lines = [l.removesuffix('\r') for l in text.split('\n')]
    lines = [l for l in lines if l.strip()]
    if lines and all(URL.fullmatch(l) for l in lines):
        return 'text/uri-list'
    return 'text/plain'


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument('graph', help='the directory of a graph of node files')
    parser.add_argument('--jobs', type=int, default=4)
    parser.add_argument(
        '--download', action='store_true',
        help="also read files that iCloud Drive has to download first",
    )
    args = parser.parse_args()
    if not os.path.isdir(args.graph):
        sys.exit(f'there is no directory {args.graph} (no-graph-directory)')

    paths, away, others = [], 0, 0
    with os.scandir(args.graph) as entries:
        for entry in entries:
            if not DATA_FILE.fullmatch(entry.name):
                continue
            info = entry.stat(follow_symlinks=False)
            if not stat.S_ISREG(info.st_mode):
                others += 1
            elif getattr(info, 'st_flags', 0) & SF_DATALESS and not args.download:
                away += 1
            else:
                paths.append(os.path.abspath(entry.path))

    old = load_old_detection()

    def types(path):
        try:
            return old.get_mimetype_and_extension(path)[0], new_type(path)
        except (OSError, subprocess.CalledProcessError) as e:
            return e

    pairs, failures = collections.Counter(), collections.Counter()
    # the old detection prints the names of some files
    with contextlib.redirect_stdout(io.StringIO()):
        with concurrent.futures.ThreadPoolExecutor(args.jobs) as pool:
            for number, found in enumerate(pool.map(types, paths), 1):
                if isinstance(found, Exception):
                    failures[type(found).__name__] += 1
                else:
                    pairs[found] += 1
                if number % 1000 == 0:
                    print(f'{number} of {len(paths)}', file=sys.stderr)

    different = {pair: n for pair, n in pairs.items() if pair[0] != pair[1]}
    print(f'{pairs.total()} data files, {sum(different.values())} with different types')
    if different:
        print(f'{"files":>8}  {"old":<32}  new')
        for (a, b), n in sorted(different.items(), key=lambda x: (-x[1], x[0])):
            print(f'{n:>8}  {a:<32}  {b}')
    for name, n in sorted(failures.items()):
        print(f'{n} files could not be read ({name})')
    if others:
        print(f'{others} left out: not regular files')
    if away:
        print(f'{away} left out: not on this Mac, only in iCloud (see --download)')


if __name__ == '__main__':
    main()
