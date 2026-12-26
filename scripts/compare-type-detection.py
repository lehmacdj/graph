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
import json
import os
import pathlib
import re
import stat
import subprocess
import sys

DATA_FILE = re.compile(r'[0-9A-Za-z]{12}\.(?!json$|meta\.json|json\.unparsable)[^/]+')
URL = re.compile(r'[A-Za-z][A-Za-z0-9+.-]*://\S+')
MARKDOWN_NAME = re.compile(r'\.(md|markdown)$', re.IGNORECASE)
FENCE = re.compile(r'^ {0,3}```[^`]*$')
CLOSING_FENCE = re.compile(r'^ {0,3}```\s*$')
ITEM = re.compile(r'^\s*(?:([-*+])|\d{1,9}([.)])) +\S')
SIGNS = {
    'heading': re.compile(r'^#{1,6} +\S'),
    'link': re.compile(r'\[[^\]]*\]\([^()\s]+\)'),
    'task': re.compile(r'^\s*[-*+] \[[ xX]\] '),
    'bold': re.compile(r'\*\*[^\s*](?:[^*]*[^\s*])?\*\*'),
    'table': re.compile(r'^\s*\|?\s*:?-+:?\s*(?:\|\s*:?-+:?\s*)+\|?\s*$'),
}
# file(1) takes notes with commas for CSV, and with a date for mail
WEAK_GUESSES = {'text/plain', 'text/csv', 'message/rfc822'}
TYPES = {
    known['mime']: known
    for known in json.loads(
        (pathlib.Path(__file__).parent.parent / 'shared/file-types.json').read_text())['types']
}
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


def markdown_signs(lines):
    """The different signs of Markdown outside fenced code."""
    signs, last_item, i = set(), None, 0
    while i < len(lines):
        line = lines[i]
        if FENCE.match(line):
            end = next(
                (j for j in range(i + 1, len(lines)) if CLOSING_FENCE.match(lines[j])), None)
            if end is not None:
                signs.add('fence')
                last_item, i = None, end + 1
                continue
        signs |= {name for name, sign in SIGNS.items() if sign.search(line)}
        if item := ITEM.match(line):
            kind = item[1] or item[2]
            if kind == last_item:
                signs.add('list')
            last_item = kind
        elif line.strip() and not line[0].isspace():
            last_item = None
        i += 1
    return signs


def extension_of(name):
    """What follows the last dot of a file's name or of the last part of a URL's path"""
    if '://' in name:
        path = re.split('[?#]', name.split('://', 1)[1])[0]
        name = path.rsplit('/', 1)[1] if '/' in path else ''
    return name.rsplit('.', 1)[1].lower() if '.' in name else ''


def kinds_of(mime):
    """The type and all that it is a kind of, by the table"""
    kinds, todo = set(), [mime]
    while todo:
        kind = todo.pop()
        if kind not in kinds:
            kinds.add(kind)
            todo += TYPES.get(kind, {}).get('kindOf', [])
    return kinds


def is_text(kinds):
    return any(kind.startswith('text/') for kind in kinds)


def found_type(answer, content, names):
    """The type of a content in a graph without types, given what file(1) says and
    the names that it was imported from; and for Markdown, what decided"""
    try:
        text = content.decode('utf8')
    except UnicodeDecodeError:
        text = None
    if text is not None and (chr(0) in text or answer == 'application/pdf'):
        text = None
    lines = [l.removesuffix('\r') for l in content.decode('utf8', 'replace').split('\n')]
    filled = [l for l in lines if l.strip()]
    if text and filled and all(URL.fullmatch(l) for l in filled):
        return 'text/uri-list', None
    shows_text = content and (text is not None or answer.startswith('text/'))

    def usable(mime, name):
        kinds = kinds_of(mime)
        if answer == 'text/html' and '://' in name and 'text/html' not in kinds:
            return False
        if not content:
            return True
        if shows_text:
            return is_text(kinds) and mime != 'text/uri-list'
        if answer == 'application/octet-stream':
            return not is_text(kinds)
        return answer in kinds

    for name in names:
        extension = extension_of(name)
        for mime, known in TYPES.items():
            if extension in known.get('extensions', []) and usable(mime, name):
                return mime, 'its name' if mime == 'text/markdown' else None
    if not content:
        return 'text/plain', None
    if not shows_text:
        return answer, None
    if answer not in WEAK_GUESSES and is_text(kinds_of(answer)):
        return answer, None
    if len(markdown_signs(lines)) >= 2:
        return 'text/markdown', 'signs in the text'
    return 'text/plain', None


def new_type(path, names):
    answer = subprocess.run(
        ['file', '--brief', '--mime-type', '--', path],
        capture_output=True, text=True, check=True,
    ).stdout.split('\n')[0].strip().lower()
    with open(path, 'rb') as f:
        content = f.read(65536)
        # only a content that can be text is read whole
        if b'\0' not in content and answer != 'application/pdf':
            content += f.read()
    return found_type(answer, content, sorted(names))


def names_of(path):
    """The labels of the edges that lead to the data's node"""
    try:
        node = json.loads(pathlib.Path(path[:path.rindex('/') + 13] + '.json').read_bytes())
        return [edge['t'] for edge in node['incoming']]
    except (OSError, ValueError, KeyError, TypeError):
        return []


def check_vectors():
    path = pathlib.Path(__file__).parent.parent / 'docs/storage-sync-vectors/types.json'
    wrong = 0
    for case in json.loads(path.read_text())['cases']:
        names = [case['name']] if 'name' in case else []
        found, _ = found_type(case['file'], bytes.fromhex(case['hex']), names)
        if found != case['type']:
            wrong += 1
            print(f'{case["note"]}: {found} instead of {case["type"]}')
    sys.exit(f'{wrong} cases differ' if wrong else None)


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument('graph', nargs='?', help='the directory of a graph of node files')
    parser.add_argument(
        '--check-vectors', action='store_true',
        help='only test the new detection, against docs/storage-sync-vectors/types.json',
    )
    parser.add_argument('--jobs', type=int, default=4)
    parser.add_argument(
        '--download', action='store_true',
        help="also read files that iCloud Drive has to download first",
    )
    args = parser.parse_args()
    if args.check_vectors:
        check_vectors()
    if args.graph is None:
        parser.error('name the directory of a graph')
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
            return old.get_mimetype_and_extension(path)[0], *new_type(path, names_of(path))
        except (OSError, subprocess.CalledProcessError) as e:
            return e

    pairs, markdown, failures = (collections.Counter() for _ in range(3))
    # the old detection prints the names of some files
    with contextlib.redirect_stdout(io.StringIO()):
        with concurrent.futures.ThreadPoolExecutor(args.jobs) as pool:
            for number, found in enumerate(pool.map(types, paths), 1):
                if isinstance(found, Exception):
                    failures[type(found).__name__] += 1
                else:
                    pairs[found[:2]] += 1
                    if found[2]:
                        markdown[found[2]] += 1
                if number % 1000 == 0:
                    print(f'{number} of {len(paths)}', file=sys.stderr)

    different = {pair: n for pair, n in pairs.items() if pair[0] != pair[1]}
    print(f'{pairs.total()} data files, {sum(different.values())} with different types')
    if different:
        print(f'{"files":>8}  {"old":<32}  new')
        for (a, b), n in sorted(different.items(), key=lambda x: (-x[1], x[0])):
            print(f'{n:>8}  {a:<32}  {b}')
    for reason, n in sorted(markdown.items()):
        print(f'{n} are Markdown by {reason}')
    for name, n in sorted(failures.items()):
        print(f'{n} files could not be read ({name})')
    if others:
        print(f'{others} left out: not regular files')
    if away:
        print(f'{away} left out: not on this Mac, only in iCloud (see --download)')


if __name__ == '__main__':
    main()