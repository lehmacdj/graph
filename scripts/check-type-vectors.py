#!/usr/bin/env python3
"""Check docs/storage-sync-vectors/types.json with a detection of its own.

It is written apart from the code of ge and from the generator of the vectors. The reasons for
the rules are in docs/storage-sync-next/imports-types-and-migration.md, "How a type is found".
"""

import json
import pathlib
import re
import sys

URL = re.compile(r'[A-Za-z][A-Za-z0-9+.-]*://\S+')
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
    the names that it was imported from"""
    try:
        text = content.decode('utf8')
    except UnicodeDecodeError:
        text = None
    if text is not None and (chr(0) in text or answer == 'application/pdf'):
        text = None
    lines = [l.removesuffix('\r') for l in content.decode('utf8', 'replace').split('\n')]
    filled = [l for l in lines if l.strip()]
    if text and filled and all(URL.fullmatch(l) for l in filled):
        return 'text/uri-list'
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
                return mime
    if not content:
        return 'text/plain'
    if not shows_text:
        return answer
    if answer not in WEAK_GUESSES and is_text(kinds_of(answer)):
        return answer
    if len(markdown_signs(lines)) >= 2:
        return 'text/markdown'
    return 'text/plain'


def check_vectors():
    path = pathlib.Path(__file__).parent.parent / 'docs/storage-sync-vectors/types.json'
    wrong = 0
    for case in json.loads(path.read_text())['cases']:
        names = [case['name']] if 'name' in case else []
        found = found_type(case['file'], bytes.fromhex(case['hex']), names)
        if found != case['type']:
            wrong += 1
            print(f'{case["note"]}: {found} instead of {case["type"]}')
    sys.exit(f'{wrong} cases differ' if wrong else None)


if __name__ == '__main__':
    check_vectors()
