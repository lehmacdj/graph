#!/usr/bin/env python3
"""Checks or replaces our copy of SQLite, shared/sqlite/sqlite3.c and sqlite3.h.

    scripts/update-sqlite.py --check [<directory>]   compares it with its hashes
    scripts/update-sqlite.py 3.54.1                  replaces it with this release

Both files are byte for byte those that sqlite.org releases, and are compiled with the
options that a release has by default, in every program. We never patch them, and give the
compiler no SQLITE_ options: what a program needs, it sets when it opens a database.

Where the hashes in shared/sqlite/SHA3-256 come from:

- sqlite3.c: the release log of the version, https://www.sqlite.org/releaselog/3_54_1.html,
  which gives a "SHA3-256 for sqlite3.c". (The download page has hashes of the archives, but
  only of the newest version.) An update compares the file with it before it writes anything.
- sqlite3.h: sqlite.org gives none. sqlite3.c has a copy of the header in it, which has to be
  the same but for what the amalgamation changes there (`released`). The hash is that of the
  file which passed this.

--check needs no network. It compares the files with the hashes, and the header with the copy
again.
"""

import argparse
import hashlib
import io
import pathlib
import re
import sys
import urllib.request
import zipfile

SITE = 'https://www.sqlite.org/'
DIRECTORY = pathlib.Path(__file__).resolve().parent.parent / 'shared' / 'sqlite'
HASHES = 'SHA3-256'
NAMES = ['sqlite3.c', 'sqlite3.h']


def sha3(content):
    return hashlib.sha3_256(content).hexdigest()


def released(copy):
    """The header that the amalgamation has this copy of. This way round, each line has only
    one form that is right; from the header to the copy, `#if 0` would do for
    `#ifdef __cplusplus` as well."""
    header = copy.replace(b'\n#if 0\n', b'\n#ifdef __cplusplus\n').replace(
        b'\nSQLITE_API const char sqlite3_version[] = SQLITE_VERSION;\n',
        b'\nSQLITE_API SQLITE_EXTERN const char sqlite3_version[];\n',
    )
    # the variables, which are declared like the functions but for the parentheses
    header = re.sub(rb'\nSQLITE_API (char \*\w+;\n)', rb'\nSQLITE_API SQLITE_EXTERN \1', header)
    return header.removesuffix(b'\n')


def check_header(files):
    source = files['sqlite3.c']
    begin = source.find(b'/************** Begin file sqlite3.h ')
    end = source.find(b'/************** End of sqlite3.h ')
    copy = source[source.find(b'\n', begin) + 1:end]
    if begin < 0 or end < begin or files['sqlite3.h'] != released(copy):
        sys.exit("sqlite3.h isn't the header that sqlite3.c has in it (header-differs)")


def check(directory):
    files = {name: (directory / name).read_bytes() for name in NAMES}
    hashes = dict(
        reversed(line.split()) for line in (directory / HASHES).read_text().splitlines()
    )
    if sorted(hashes) != NAMES:
        sys.exit(f'{directory / HASHES} must have a hash of each of {NAMES} (hashes-missing)')
    check_header(files)
    for name in NAMES:
        if sha3(files[name]) != hashes[name]:
            sys.exit(
                f"{directory / name} isn't the file that sqlite.org released: it was changed,"
                f' but we never patch SQLite. "scripts/update-sqlite.py <version>" writes it'
                f' anew (hash-differs)'
            )
    version = re.search(rb'#define SQLITE_VERSION +"([^"]+)"', files['sqlite3.h'])[1].decode()
    print(f'SQLite {version}, as sqlite.org released it')


def download(path):
    request = urllib.request.Request(SITE + path, headers={'User-Agent': 'curl'})
    with urllib.request.urlopen(request, timeout=60) as response:
        return response.read()


def update(version):
    numbers = [int(number) for number in version.split('.')]
    log = download(f'releaselog/{"_".join(map(str, numbers))}.html').decode()
    text = re.sub(r'\s+', ' ', re.sub(r'<[^>]*>', ' ', log))
    published = re.search(r'SHA3-256 for sqlite3\.c: ([0-9a-f]{64})', text)
    year = re.search(rf'SQLite Release {re.escape(version)} On (\d{{4}})-', text)
    if not published or not year:
        sys.exit(f'the release log of {version} gives no hash or date (no-hash)')
    name = 'sqlite-amalgamation-%d%02d%02d00' % tuple(numbers)
    # Read in memory: nothing of it is used or written before it is compared.
    archive = zipfile.ZipFile(io.BytesIO(download(f'{year[1]}/{name}.zip')))
    files = {each: archive.read(f'{name}/{each}') for each in NAMES}
    if sha3(files['sqlite3.c']) != published[1]:
        sys.exit("sqlite3.c isn't the one of the release log; nothing was changed (hash-differs)")
    check_header(files)
    for each in NAMES:
        (DIRECTORY / each).write_bytes(files[each])
    (DIRECTORY / HASHES).write_text(
        ''.join(f'{sha3(files[each])}  {each}\n' for each in NAMES)
    )
    check(DIRECTORY)


def main():
    parser = argparse.ArgumentParser(
        description=__doc__, formatter_class=argparse.RawDescriptionHelpFormatter
    )
    what = parser.add_mutually_exclusive_group(required=True)
    what.add_argument('version', nargs='?', help='a release, such as 3.54.1')
    what.add_argument(
        '--check', nargs='?', const=DIRECTORY, type=pathlib.Path, metavar='directory'
    )
    arguments = parser.parse_args()
    if arguments.check:
        check(arguments.check)
    elif re.fullmatch(r'\d+\.\d+\.\d+', arguments.version):
        update(arguments.version)
    else:
        parser.error('a version has three numbers, such as 3.54.1')


if __name__ == '__main__':
    main()
