#!/usr/bin/env python3
"""Rehearse the migration of a graph of node files to a synced SQLite graph.

rehearse-migration.py generate <new directory> [--size small|full] [--seed N]
rehearse-migration.py rehearse <source> [<new directory>] --ge <ge> \\
    (--graph-syncd <graph-syncd> | --local)

generate makes a graph of node files that is like a personal one: about 50,000
nodes and 3 GB of data (small: 2,000 and 30 MB). The same seed makes the same
graph.

rehearse takes a graph of node files, which it never writes to, and goes
through the whole migration in the new directory: import, check-types, a
comparison of what ge lists of every node before and after, a backup, syncing
with a bucket in a local directory, a second device, edits on both, a backup of
the synced graph, and putting that back. It ends with whether each check passed.
It uses keys, credentials and a configuration of its own, and no network.

It prints only numbers and fixed words. What ge and graph-syncd say can hold
names and contents, so it goes to a log in the new directory, which is private,
as is everything else there. The directory stays, for you to look at and delete.
Without one, it makes one in the temporary directory. It needs about seven times
the size of the graph's data.

Stopping it with Ctrl-C, SIGTERM or SIGHUP ends the programs that it started.
Exit status: 0 if every check passed, 1 if one failed or a step couldn't be
done, 2 for a mistake in the arguments, 130 if it was stopped.
"""

import argparse
import concurrent.futures
import contextlib
import ctypes
import datetime
import hashlib
import json
import os
import pathlib
import plistlib
import random
import re
import shlex
import shutil
import signal
import sqlite3
import subprocess
import sys
import tempfile
import threading
import time
import traceback
import unicodedata
from collections import Counter, defaultdict

SHARED = pathlib.Path(__file__).resolve().parent.parent / 'shared'
BASE62 = '0123456789ABCDEFGHIJKLMNOPQRSTUVWXYZabcdefghijklmnopqrstuvwxyz'
ORIGIN = '000000000000'
SYSTEM_NODES = '0daCJjMrQel8'
TAGS = 'pbYxBO6fzBQV'
IMPORT_DATES = 'S00KkOYoVpFu'
FILE_HASHES = 'AhQufiPzgyRf'
IMPORT_URLS = 'a0fVkm0kR7KE'
HISTORICAL = '3JJvxFUHGAA1'
SEQUENCE_IDS = 'VEfLhuTgZ88Z'
FILE_EXTENSIONS = 'zsBuPkn5mh8F'
MIME_TYPES = '927u9Xyky2pC'
HTTPS = 'IEF5acK3lPYh'
# ge takes none of these for a tag
NO_TAGS = {IMPORT_DATES, FILE_HASHES, IMPORT_URLS, SEQUENCE_IDS}
# the edges that every graph of node files has between its system nodes
SYSTEM_EDGES = [
    (SYSTEM_NODES, 'origin', ORIGIN),
    (SYSTEM_NODES, 'tags', TAGS),
    (SYSTEM_NODES, 'import-dates', IMPORT_DATES),
    (SYSTEM_NODES, 'file-hashes', FILE_HASHES),
    (SYSTEM_NODES, 'import-urls', IMPORT_URLS),
    (SYSTEM_NODES, 'historical-special-nodes', HISTORICAL),
    (HISTORICAL, 'sequence-ids', SEQUENCE_IDS),
    (SYSTEM_NODES, 'mime-types', MIME_TYPES),
    (SYSTEM_NODES, 'file-extensions', FILE_EXTENSIONS),
]


# --- generate ----------------------------------------------------------------

SIZES = {'small': (2_000, 30_000_000), 'full': (50_000, 3_000_000_000)}
WORDS = (
    'garden notes travel winter bridge recipe light paper river music photo'
    ' sketch letter summer harbor market window lecture budget invoice thesis'
    ' concert mountain cabin library ferry poster ceramic orchard tram'
).split()
ACCENTED = (
    'Café Überweisung Ångström naïve Zürich señal crème Kraków façade Málaga'
    ' déjà Þingvellir Čeština Hà_Nội がぎぐ 한국어'
).split()
OTHER_SCRIPTS = ['写真', 'Москва', 'עברית', '🌸', 'ελληνικά']
# extension, share of the files, usual size (the sizes are scaled to the total)
KINDS = [
    ('jpg', 42, 1.0), ('png', 20, 1.5), ('webp', 4, 0.8), ('gif', 3, 3.0),
    ('pdf', 7, 5.0), ('txt', 5, 0.02), ('md', 6, 0.04), ('html', 3, 0.5),
    ('json', 2, 0.1), ('csv', 1, 0.2), ('uri', 1, 0.001), ('mp4', 2, 40.0),
    ('mp3', 1, 15.0), ('docx', 1, 1.0), ('zip', 1, 6.0), ('bin', 0.7, 0.5),
    ('empty', 0.3, 0.0),
]
HEADS = {
    'jpg': b'\xff\xd8\xff\xe0\x00\x10JFIF\x00\x01\x01\x00\x00\x01\x00\x01\x00\x00',
    'png': b'\x89PNG\r\n\x1a\n\x00\x00\x00\rIHDR\x00\x00\x04\x00\x00\x00\x03\x00\x08\x02'
           b'\x00\x00\x00',
    'webp': b'RIFF\x00\x10\x00\x00WEBPVP8 ',
    'gif': b'GIF89a\x40\x01\xf0\x00\xf7\x00\x00',
    'pdf': b'%PDF-1.4\n%\xe2\xe3\xcf\xd3\n',
    'mp4': b'\x00\x00\x00\x20ftypisom\x00\x00\x02\x00isomiso2avc1mp41',
    'mp3': b'ID3\x03\x00\x00\x00\x00\x00\x00\xff\xfb\x90\x64',
    'docx': b'PK\x03\x04\x14\x00\x00\x00\x08\x00',
    'zip': b'PK\x03\x04\x14\x00\x00\x00\x08\x00',
    'bin': b'\x00\x01\x02\x03',
}


def set_attribute(path, name, value):
    """Set an extended attribute, for which Python has nothing on macOS."""
    libc = ctypes.CDLL(None, use_errno=True)
    result = libc.setxattr(
        os.fsencode(path), name.encode(), value, ctypes.c_size_t(len(value)),
        ctypes.c_uint32(0), ctypes.c_int(0))
    if result != 0:
        raise OSError(ctypes.get_errno(), 'setxattr failed')


class Generator:
    def __init__(self, directory, node_count, data_bytes, seed, with_obstacles):
        self.directory = directory
        self.with_obstacles = with_obstacles
        self.node_count = node_count
        self.data_bytes = data_bytes
        self.rng = random.Random(seed)
        self.nodes = {ORIGIN}
        self.edges = set(SYSTEM_EDGES)
        self.nodes.update(n for s, _, o in SYSTEM_EDGES for n in (s, o))
        self.dates = {}
        self.text_block = ' '.join(self.rng.choices(WORDS + ACCENTED, k=60_000)).encode()

    def chance(self, p):
        return self.rng.random() < p

    def node(self):
        while True:
            n = ''.join(self.rng.choices(BASE62, k=12))
            # the ids of a SQLite graph's own nodes are as unlikely
            if n not in self.nodes:
                self.nodes.add(n)
                return n

    def skewed(self, things):
        """One of them, the first ones much more often."""
        return things[int(len(things) * self.rng.random() ** 3)]

    def name(self):
        words = self.rng.choices(WORDS, k=self.rng.randint(1, 3))
        if self.chance(0.12):
            words.append(self.rng.choice(ACCENTED))
        if self.chance(0.03):
            words.append(self.rng.choice(OTHER_SCRIPTS))
        text = self.rng.choice([' ', ' ', '-', '_']).join(words)
        # macOS programs of old wrote names decomposed
        return unicodedata.normalize('NFD' if self.chance(0.4) else 'NFC', text)

    def file_name(self, extension):
        rng = self.rng
        kind = '' if extension in ('empty', 'bin') else '.' + extension
        shapes = [self.name() + kind, f'{self.name()} ({rng.randint(1, 9)}){kind}']
        if extension == 'jpg':
            shapes += [f'IMG_{rng.randint(0, 9999):04}.JPG', f'DSC0{rng.randint(0, 9999):04}.jpg']
        if extension == 'png':
            shapes += [
                f'{rng.randint(10**7, 10**8)}_p{rng.randint(0, 5)}.png',
                f'Screenshot 20{rng.randint(15, 25)}-0{rng.randint(1, 9)}-1{rng.randint(0, 9)}'
                f' at 1{rng.randint(0, 9)}.22.{rng.randint(10, 59)}.png',
            ]
        return rng.choice(shapes)

    def add_time(self, n):
        """Put the node into the tree of dates, as ge does when it makes one."""
        rng = self.rng
        day = datetime.date(2015, 1, 1) + datetime.timedelta(
            days=int(3900 * rng.random() ** 0.7) // self.day_step * self.day_step)
        parent = IMPORT_DATES
        parts = (f'{day.year}', f'{day.month:02}', f'{day.day:02}')
        for depth, part in enumerate(parts, 1):
            if parts[:depth] not in self.dates:
                self.dates[parts[:depth]] = self.node()
                self.edges.add((parent, part, self.dates[parts[:depth]]))
            parent = self.dates[parts[:depth]]
        self.edges.add((
            parent,
            f'{rng.randint(0, 23):02}:{rng.randint(0, 59):02}:{rng.randint(0, 59):02}'
            f'.{rng.randrange(10**12):012}',
            n))

    def text(self, size):
        start = self.rng.randrange(len(self.text_block))
        block = (self.text_block[start:] + self.text_block) * (size // len(self.text_block) + 1)
        return block[:size].decode(errors='ignore').encode()

    def contents(self, kind, size):
        rng = self.rng
        if kind == 'empty':
            return b''
        mark = f'{rng.randrange(10**9)}'
        if kind == 'uri':
            return f'https://example.org/{mark}\n'.encode()
        if kind == 'txt':
            return self.text(size) + f'\n{mark}\n'.encode()
        if kind == 'md':
            return f'# Notes {mark}\n\n- one\n- two\n\n'.encode() + self.text(size)
        if kind == 'html':
            return (b'<!DOCTYPE html>\n<html><head><title>' + mark.encode()
                    + b'</title></head><body><p>' + self.text(size) + b'</p></body></html>\n')
        if kind == 'json':
            return json.dumps({'id': mark, 'text': self.text(size).decode()}).encode()
        if kind == 'csv':
            rows = [f'{i},{rng.randrange(1000)},{mark}' for i in range(max(3, size // 20))]
            return ('n,value,mark\n' + '\n'.join(rows) + '\n').encode()
        return HEADS[kind] + rng.randbytes(size)

    def generate(self):
        rng, count = self.rng, self.node_count
        self.day_step = max(1, 3900 * 25 // count)
        os.makedirs(self.directory)

        # folders and topics, a tree with some links across
        topics = [ORIGIN]
        for _ in range(count // 4):
            n = self.node()
            self.edges.add((self.skewed(topics), self.name(), n))
            topics.append(n)
        for _ in range(count // 8):
            self.edges.add((rng.choice(topics), self.name(), rng.choice(topics)))
        inbox = self.node()
        self.edges.add((ORIGIN, 'inbox', inbox))

        texts = {}
        notes = []
        for _ in range(count // 5):
            n = self.node()
            notes.append(n)
            self.edges.add((self.skewed(topics), self.name(), n))
            size = int(min(20_000, rng.lognormvariate(5, 1.3)))
            texts[n] = self.contents('md', size) if self.chance(0.2) else self.text(size) or b'x'
        for n in rng.sample(topics[1:], count // 40):
            described = self.node()
            self.edges.add((n, 'description', described))
            texts[described] = self.text(rng.randint(20, 300))

        kinds = rng.choices(
            [k for k, _, _ in KINDS], [share for _, share, _ in KINDS], k=int(count * 0.4))
        usual = {k: size for k, _, size in KINDS}
        relative = [usual[k] * rng.lognormvariate(0, 0.9) for k in kinds]
        # one large video
        kinds.append('mp4')
        relative.append(sum(relative) / 20)
        scale = self.data_bytes / sum(relative)
        hosts = [f'site{i}.example' for i in range(max(3, count // 150))] + ['bücher.example']
        files = []
        self.written = 0
        for i, (kind, size) in enumerate(zip(kinds, relative)):
            n = self.node()
            files.append((n, kind))
            data = self.contents(kind, int(size * scale))
            self.write_data(n, data)
            self.edges.add((FILE_HASHES, hashlib.sha512(data).hexdigest(), n))
            name = self.file_name(kind)
            if self.chance(0.6):
                host = self.skewed(hosts)
                path = f'{rng.choice(WORDS)}/{i}/{name.replace(" ", "%20")}'
                query = f'?width={rng.randint(100, 4000)}' if self.chance(0.1) else ''
                url = f'{host}/{path}{query}'
                self.edges.add((IMPORT_URLS, 'https://' + url, n))
                if self.chance(0.02):
                    self.edges.add((IMPORT_URLS, 'http://' + url, n))
                parent = inbox if self.chance(0.05) else self.skewed(topics)
                self.edges.add((parent, self.name() if self.chance(0.5) else '', n))
            else:
                self.edges.add((self.skewed(topics), name, n))
            if self.chance(0.03):
                tags = plistlib.dumps(
                    [f'{self.name()}\n{rng.randint(0, 7)}'], fmt=plistlib.FMT_BINARY)
                set_attribute(
                    self.path(n, 'data'), 'com.apple.metadata:_kMDItemUserTags', tags)
        for n, data in texts.items():
            self.write_data(n, data)

        ids = [n for n, _ in files]
        things = ids + notes + topics[1:]
        self.add_tags_and_lists(ids, topics, things)
        self.add_types(files, notes)
        self.add_unusual(topics, notes)
        dated = things + list(texts)
        for n in dict.fromkeys(dated):
            if self.chance(0.93):
                for _ in range(1 if self.chance(0.85) else rng.randint(2, 4)):
                    self.add_time(n)
        # what an old ge did with the days themselves
        for n in rng.sample(sorted(self.dates.values()), len(self.dates) // 20):
            self.add_time(n)
        for i, n in enumerate(rng.sample(topics + notes, count // 10)):
            self.edges.add((SEQUENCE_IDS, str(i), n))
        for date, n in sorted(self.dates.items())[:5]:
            self.edges.add((SEQUENCE_IDS, '9' + ''.join(date), n))
        # the rest are people and places, which only have links
        while len(self.nodes) < count:
            n = self.node()
            for _ in range(rng.randint(1, 3)):
                self.edges.add((self.skewed(topics), self.name(), n))
            if self.chance(0.5):
                self.edges.add((n, self.name(), rng.choice(things)))
            self.add_time(n)
        if self.with_obstacles:
            self.add_obstacles(topics)
        self.write_nodes()

    def new_id(self):
        """The id of no node"""
        return ''.join(self.rng.choices(BASE62, k=12))

    def add_obstacles(self, topics):
        """Links and files that the import refuses."""
        rng = self.rng
        by_depth = {
            depth: rng.sample(sorted(n for d, n in self.dates.items() if len(d) == depth), 2)
            for depth in (2, 3)}
        (month, other_month), (day, other_day) = by_depth[2], by_depth[3]
        for places, count in (((day, other_day), 13), ((month, other_month), 7)):
            for i in range(count):
                self.edges.add((places[i % 2], f'{self.name()} {i}', rng.choice(topics)))
        for places, count in (
                ((day, other_day), 4), ((month,), 1), ((IMPORT_DATES,), 3), ((FILE_HASHES,), 2)):
            for i in range(count):
                self.edges.add((rng.choice(topics), f'{self.name()} {i}', places[i % len(places)]))
        # days that a user made into lists, and one that a wrong date leads to too
        days = [n for d, n in self.dates.items() if len(d) == 3 and n not in (day, other_day)]
        for label, n in zip(('favorites', 'worse'), days):
            self.edges.add((rng.choice(topics), label, n))
            self.edges |= {(n, '', member) for member in rng.sample(topics, 6)}
        date = next(d for d, n in self.dates.items() if n == days[2])
        self.edges.add((self.dates[date[:2]], '32', days[2]))
        # what iCloud makes of a file that two devices changed
        with_data = [n for n in topics + sorted(self.nodes) if os.path.exists(self.path(n, 'data'))][:2]
        without = next(n for n in topics if n != ORIGIN and not os.path.exists(self.path(n, 'data')))
        for n, i in ((with_data[0], 2), (with_data[1], 2), (without, 2), (self.new_id(), 2)):
            with open(os.path.join(self.directory, f'{n} {i}.data'), 'wb') as f:
                if n == with_data[0]:
                    with open(self.path(n, 'data'), 'rb') as original:
                        f.write(original.read())
                else:
                    f.write(self.text(100))
        orphans = [self.new_id() + '.data' for _ in range(8)]
        for name in orphans + [
                f'{topics[1]} 2.json', f'.{self.node()}.data.icloud', 'notes.txt', 'a "list".csv',
                'Thumbs.db']:
            with open(os.path.join(self.directory, name), 'wb') as f:
                f.write(self.text(100))

    def add_tags_and_lists(self, ids, topics, things):
        rng = self.rng
        tags = []
        for i in range(max(5, self.node_count // 300)):
            t = self.node()
            tags.append(t)
            self.edges.add((TAGS, f'{self.name()} {i}' if self.chance(0.3) else f'tag{i}', t))
        for n in rng.sample(things, len(things) // 2):
            for _ in range(rng.choice([1, 1, 1, 2, 3])):
                # some of these links say something about the tag
                label = self.name() if self.chance(0.01) else ''
                self.edges.add((self.skewed(tags), label, n))
        for label, share in (('favorites', 40), ('worse', 150)):
            for n in rng.sample(topics, max(2, len(topics) // share)):
                members = self.node()
                self.edges.add((n, label, members))
                for member in rng.sample(ids, min(len(ids), rng.randint(1, 30))):
                    self.edges.add((members, 'best' if self.chance(0.01) else '', member))
                self.edges.add((members, 'best', rng.choice(ids)))
                # makes no member
                self.edges.add((members, 'description', rng.choice(topics)))
        for t in tags[:5]:
            self.edges.add((t, 'description', rng.choice(topics)))
            # one node by a link with a label and one without
            self.edges |= {(t, label, topics[0]) for label in ('', 'first')}
        # lists whose links make no members
        for n in (IMPORT_URLS, TAGS):
            self.edges.add((rng.choice(topics), 'favorites', n))

    def add_types(self, files, notes):
        """The types that a user has given by hand."""
        by_kind = defaultdict(list)
        for n, kind in files:
            by_kind[kind].append(n)
        for kind in ('jpg', 'pdf'):
            t = self.node()
            self.edges.add((FILE_EXTENSIONS, kind, t))
            for n in by_kind[kind][::7]:
                self.edges.add((t, '', n))
        for top, sub, members in (
                ('image', 'png', by_kind['png'][::5]), ('text', 'markdown', notes[::50])):
            k, t = self.node(), self.node()
            self.edges |= {(MIME_TYPES, top, k), (k, sub, t)}
            for n in members:
                self.edges.add((t, '', n))

    def add_unusual(self, topics, notes):
        rng = self.rng
        # links that are the same once their labels are in NFC
        for word in ACCENTED[:8]:
            s, o = rng.sample(topics, 2)
            self.edges |= {(s, unicodedata.normalize(f, word), o) for f in ('NFC', 'NFD')}
        for label in (
                'a "quoted" one', 'back\\slash', 'two\nlines', 'tab\there', '--option', '.', '/',
                'name', 'merged-into', 'kind-of', 'labels', 'x@y', '#hash', '\x01' + '2 digits',
                ' space around ', 'שלום abc', 'now', 'l' * 200,
                'long label ' * 150, 'very long label ' * 6_000):
            self.edges.add((rng.choice(topics), label, rng.choice(notes)))
        for _ in range(self.node_count // 200):
            label = ' '.join(rng.choices(WORDS + ACCENTED, k=rng.randint(60, 600)))
            self.edges.add((rng.choice(topics), label, rng.choice(notes)))
        loop = rng.choice(topics)
        self.edges.add((loop, 'self', loop))

    def path(self, n, extension):
        return os.path.join(self.directory, f'{n}.{extension}')

    def write_data(self, n, data):
        path = self.path(n, 'data')
        with open(path, 'wb') as f:
            f.write(data)
        date = 1_420_000_000 + self.rng.randrange(330_000_000)
        os.utime(path, (date, date))
        self.written += len(data)

    def write_nodes(self):
        both = {n: {'id': n, 'incoming': [], 'outgoing': []} for n in self.nodes}
        for s, t, o in sorted(self.edges):
            both[s]['outgoing'].append({'t': t, 'n': o})
            both[o]['incoming'].append({'t': t, 'n': s})
        for n, node in both.items():
            with open(self.path(n, 'json'), 'w', encoding='utf-8') as f:
                json.dump(node, f, separators=(',', ':'), ensure_ascii=False)
        with open(os.path.join(self.directory, '.DS_Store'), 'wb') as f:
            f.write(b'\x00\x00\x00\x01Bud1')


def generate(options):
    nodes, size = SIZES[options.size]
    nodes, size = options.nodes or nodes, options.data_bytes or size
    if nodes < 500:
        sys.exit('--nodes has to be at least 500')
    if os.path.lexists(options.directory):
        sys.exit('there is something at the new directory already')
    parent = os.path.dirname(os.path.abspath(options.directory))
    if shutil.disk_usage(parent).free < size + nodes * 10_000 + 10**9:
        sys.exit('there is too little free space')
    g = Generator(options.directory, nodes, size, options.seed, options.obstacles)
    g.generate()
    print(f'{len(g.nodes):,} nodes, {len(g.edges):,} edges, {g.written:,} bytes of data')
    return 0


# --- rehearse ----------------------------------------------------------------

# in st_flags: the content of the file isn't on this device (sys/stat.h of macOS)
SF_DATALESS = 0x40000000

# What may be printed of what the programs say: their codes, which are fixed words
CODES = set('''
attributes-not-imported blob-damaged blob-disappeared blob-download-failed blob-download-timeout
blob-missing
blob-too-large blobs-directory-missing clock-offset conflict-versions damaged-graph data-conflict
data-file-missing data-not-imported data-without-node database-damaged device-retired disk-full edges-not-members editor-failed
file-not-copied files-not-on-device fixed-ids-in-use graph-already-exists graph-exists
graph-in-maintenance graph-moved graph-not-found graph-not-readable graph-paused
incompatible-options invalid-changes invalid-directory key-not-here keychain-error
label-text-missing label-with-nul large-change merge-needed merge-pending needs-confirmation
newer-database newest-unknown no-credentials no-file-type no-graph-directory no-parent-directory
nodes-left-out-in-use not-a-sqlite-graph not-configured not-node-files protected-folder
prototype-database recovery-unfinished remote-changed several-types source-changed source-synced
stopped-waiting sync-error sync-notice sync-service-not-found sync-service-not-running
sync-service-not-started sync-service-stopped system-name-in-use system-node-data tags-without-name target-exists
target-in-icloud target-inside-source target-not-writable times-in-the-future
type-contradicts-data uncaught-exception unfinished-backup unfinished-import unknown-fields
unreadable-files wrong-graph-key
'''.split())
# what stops the import and is for the user to change
REFUSALS = {
    'blob-too-large': 'data files that are too large',
    'data-file-missing': 'nodes with a hash but no data file',
    'data-not-imported': 'data that can not be read',
    'data-without-node': 'data files whose name differs in capitals from their node',
    'fixed-ids-in-use': 'nodes with an id of a system node',
    'label-with-nul': 'labels with the character U+0000',
    'nodes-left-out-in-use': 'links and data at dates and system nodes that are left out',
    'no-file-type': 'no program file',
    'system-name-in-use': 'links with the name of a system node',
    'system-node-data': 'system nodes with data',
    'times-in-the-future': 'nodes with a time in the future',
    'unknown-fields': 'fields in node files that ge does not know',
    'unreadable-files': 'files of nodes that are not downloaded or no files',
}
# the label of a member edge, which no text can be
MEMBER = '\0member'
TOO_LONG = 64 * 1024
ENTRY = re.compile(
    r'^(?P<label>"(?:[^"\\\n]|\\.)*"|\*|[^\s"@*#(,]+)?(?P<id>@[0-9A-Za-z]{12})?'
    r' @(?P<to>[0-9A-Za-z]{12})(?=\s|$)', re.MULTILINE)
HEADING = re.compile(r'^@([0-9A-Za-z]{12})$', re.MULTILINE)
TAG = re.compile(r'#("(?:[^"\\]|\\.)*"|[^\s,"]+),?')
MARKS = re.compile(r'\((?:data in conflict|merged, has new changes)\)')
RECENT = re.compile(r'now|(?:in )?\d+ (?:min|hour)s?(?: ago)?')
ESCAPE = re.compile(r'\\(\d+|.)', re.DOTALL)
COLOR = re.compile(r'\x1b\[[0-9;]*m')


class Failed(Exception):
    """A step that can't be done, said in fixed words."""


class Refused(Exception):
    """The import has listed what the user has to see to first."""


class Stopped(BaseException):
    """A signal asked for the end."""


def nfc(text):
    return unicodedata.normalize('NFC', text)


def unquoted(label):
    """The text of a label as ge writes it."""
    if not label.startswith('"'):
        return label
    known = {'n': '\n', 't': '\t', 'r': '\r'}
    return ESCAPE.sub(
        lambda m: chr(int(m[1])) if m[1].isdigit() else known.get(m[1], m[1]), label[1:-1])


def file_hash(path):
    digest = hashlib.sha256()
    with open(path, 'rb') as f:
        while block := f.read(1 << 20):
            digest.update(block)
    return digest.digest()


def tree_files(directory):
    """The mode, size and modification date of everything in it, by path."""
    found = {}
    for parent, directories, files in os.walk(directory):
        for name in directories + files:
            path = os.path.join(parent, name)
            status = os.lstat(path)
            found[os.path.relpath(path, directory)] = (
                status.st_mode, 0 if name in directories else status.st_size, status.st_mtime_ns)
    return found


def tree_size(directory):
    total = files = 0
    for parent, _, names in os.walk(directory):
        for name in names:
            # the programs that write there can remove a file meanwhile
            with contextlib.suppress(FileNotFoundError):
                total += os.lstat(os.path.join(parent, name)).st_size
                files += 1
    return total, files


class Source:
    """What is in the graph of node files, as Python reads it."""

    def __init__(self, directory):
        self.files = tree_files(directory)
        self.hashes = {}
        self.outgoing = {}
        for name in self.files:
            n, extension = os.path.splitext(name)
            if not re.fullmatch('[0-9A-Za-z]{12}', n) or extension not in ('.json', '.data'):
                continue
            path = os.path.join(directory, name)
            self.hashes[name] = file_hash(path)
            if extension == '.json':
                with open(path, encoding='utf-8') as f:
                    self.outgoing[n] = [(c['t'], c['n']) for c in json.load(f)['outgoing']]
        self.data = {
            name[:-5]: digest for name, digest in self.hashes.items()
            if name.endswith('.data') and name[:-5] in self.outgoing}
        self.data_bytes = sum(self.files[n + '.data'][1] for n in self.data)
        self.edge_count = sum(map(len, self.outgoing.values()))
        # the tree of dates, whose nodes aren't imported
        self.left_out = {IMPORT_DATES: 'import-dates', FILE_HASHES: 'file-hashes'}
        level = {IMPORT_DATES: ''}
        for shape in (r'\d{4}', r'\d\d', r'\d\d'):
            level = {o: f'{date}-{t}'.lstrip('-') for n, date in level.items()
                     for t, o in self.outgoing.get(n, []) if re.fullmatch(shape, t, re.ASCII)}
            self.left_out = {**level, **self.left_out}
        for n in {n for s, _, o in SYSTEM_EDGES for n in (s, o)} - {IMPORT_DATES, FILE_HASHES}:
            self.left_out.pop(n, None)

    def node_files(self):
        return {name: h for name, h in self.hashes.items() if name.endswith('.json')}


class Link:
    """A line of a listing: the label, the node, its tags, time and marks."""

    __slots__ = ('raw', 'label', 'to', 'tags', 'time', 'marks', 'has_id')

    def __init__(self, match, rest):
        written, label_id = match['label'] or '', match['id'] or ''
        self.raw = written + label_id
        self.has_id = bool(label_id)
        self.label = (
            MEMBER if written == '.' else None if written == '*' else nfc(unquoted(written)))
        self.to = match['to']
        self.tags = frozenset(nfc(unquoted(t)) for t in TAG.findall(rest))
        rest = TAG.sub(' ', rest)
        self.marks = tuple(MARKS.findall(rest))
        time_text = ' '.join(re.sub(r'\[\+\d+\]', ' ', MARKS.sub(' ', rest)).split())
        self.time = 'recent' if RECENT.fullmatch(time_text) else time_text

    def shown(self):
        return (self.raw, self.to, tuple(sorted(self.tags)), self.time, self.marks)


def parse_listings(text):
    """The links of each node, from what "nid; ls" prints at each."""
    text = COLOR.sub('', text)
    headings = list(HEADING.finditer(text))
    listings = {}
    for heading, after in zip(headings, headings[1:] + [None]):
        block = text[heading.end():after.start() if after else len(text)]
        entries = list(ENTRY.finditer(block))
        before = block[:entries[0].start()] if entries else block
        if before.strip() not in ('', 'no targets'):
            raise Failed('a listing has a form that this script does not know')
        listings[heading[1]] = [
            Link(m, block[m.end():n.start() if n else len(block)])
            for m, n in zip(entries, entries[1:] + [None])]
    return listings


class Result:
    def __init__(self, status, out, err, seconds, memory):
        self.status, self.out, self.err = status, out, err
        self.seconds, self.memory = seconds, memory
        found = re.findall(rb'\(([a-z]+(?:-[a-z]+)+)[),: ]', out[-10**6:] + err)
        self.codes = Counter(code for code in map(bytes.decode, found) if code in CODES)

    def codes_text(self):
        return ', '.join(f'{code} ({n})' for code, n in sorted(self.codes.items()))


class Programs:
    """Runs ge and graph-syncd, logs what they say, and ends those that still run."""

    def __init__(self, options, work):
        self.ge_path = options.ge
        # so that ge can't find an installed one
        self.syncd_path = options.graph_syncd or '/usr/bin/false'
        self.work = work
        self.log_path = os.path.join(work, 'private-log.txt')
        self.log_file = open(self.log_path, 'a', encoding='utf-8')
        self.lock = threading.Lock()
        self.running = {}
        self.is_ending = False
        self.held = False
        self.pending = None
        self.killed_by_system = 0

    def on_signal(self, number, _):
        if self.held:
            self.pending = number
        elif not self.is_ending:
            self.is_ending = True
            raise Stopped(number)

    @contextlib.contextmanager
    def holding_signals(self):
        """No signal comes between the start of a program and noting its id."""
        if threading.current_thread() is not threading.main_thread():
            yield
            return
        self.held = True
        try:
            yield
        finally:
            self.held = False
        if self.pending is not None:
            number, self.pending = self.pending, None
            self.on_signal(number, None)

    def log(self, text):
        now = datetime.datetime.now().isoformat(timespec='seconds')
        with self.holding_signals(), self.lock:
            self.log_file.write(f'{now} {text}\n')
            self.log_file.flush()

    def environment(self, home):
        env = {k: v for k, v in os.environ.items() if not k.startswith('XDG_')}
        env.update(
            HOME=home, XDG_DATA_HOME=os.path.join(home, 'xdg'), EDITOR='true', VISUAL='',
            GRAPH_SYNCD=self.syncd_path, LANG='en_US.UTF-8', LC_ALL='en_US.UTF-8')
        return env

    def start(self, arguments, home, out, err):
        with self.holding_signals(), self.lock:
            if self.is_ending:
                raise Failed('the rehearsal is ending')
            # in a session of its own, so that Ctrl-C reaches it only from here
            p = subprocess.Popen(
                arguments, stdin=subprocess.DEVNULL, stdout=out, stderr=err,
                env=self.environment(home), cwd=self.work, start_new_session=True)
            self.running[p.pid] = p
        return p

    def reaped(self, p, flags=0):
        """What it used, once it has ended."""
        pid, status, usage = os.wait4(p.pid, flags)
        if pid == 0:
            return None
        p.returncode = os.waitstatus_to_exitcode(status)
        self.running.pop(p.pid, None)
        return usage

    def end(self, p):
        """End one that this script started, and wait until it has."""
        for number, patience in ((signal.SIGTERM, 60), (signal.SIGKILL, 10)):
            if p.returncode is not None:
                return
            with contextlib.suppress(ProcessLookupError):
                os.kill(p.pid, number)
            deadline = time.monotonic() + patience
            while time.monotonic() < deadline:
                try:
                    if p.returncode is not None or self.reaped(p, os.WNOHANG):
                        return
                except ChildProcessError:
                    return  # the thread that waits for it was first
                time.sleep(0.05)

    def end_all(self):
        self.is_ending = True
        left = list(self.running.values())
        for p in left:
            self.end(p)
        return len(left)

    def run(self, arguments, home, logs_output=True, on_node_files=False):
        for attempt in range(4):
            with tempfile.TemporaryFile(dir=self.work) as out, \
                    tempfile.TemporaryFile(dir=self.work) as err:
                began = time.monotonic()
                p = self.start(arguments, home, out, err)
                try:
                    usage = self.reaped(p)
                except BaseException:
                    self.end(p)
                    raise
                seconds = time.monotonic() - began
                for f in (out, err):
                    f.seek(0)
                result = Result(p.returncode, out.read(), err.read(), seconds, usage.ru_maxrss)
            text = result.out.decode(errors='replace') if logs_output else (
                f'({len(result.out)} bytes that are not logged)\n')
            command = ' '.join(arguments)
            self.log(
                f'{command[:2000]}\nexit status {result.status} after {seconds:.1f} s\n'
                f'{text[:200_000]}{result.err.decode(errors="replace")[:200_000]}')
            # macOS ends some programs that coordinate access to files, for no
            # reason of theirs
            if on_node_files and result.status == -signal.SIGKILL and attempt < 3:
                self.killed_by_system += 1
                continue
            return result


class Device:
    """A configuration, keys and credentials in files of their own, and a service."""

    def __init__(self, programs, name):
        self.programs = programs
        self.name = name
        self.home = os.path.join(programs.work, name)
        os.makedirs(self.home)
        self.graph = os.path.join(programs.work, f'graph-of-{name}')
        self.keys = os.path.join(self.home, 'keys.json')
        self.options = [
            '--config', os.path.join(self.home, 'config.json'), '--keys-file', self.keys,
            '--credentials-file', os.path.join(self.home, 'credentials.json'),
            '--no-launchctl']
        self.service = None

    def ge(self, *arguments, **options):
        more = self.options if arguments[0] == 'sync' else []
        return self.programs.run([self.programs.ge_path, *arguments, *more], self.home, **options)

    def start_service(self):
        with open(os.path.join(self.home, 'service.log'), 'ab') as log:
            self.service = self.programs.start(
                [self.programs.syncd_path, 'run', *self.options], self.home, log, log)

    def stop_service(self):
        self.programs.end(self.service)
        self.service = None

    def check_service(self):
        if self.programs.reaped(self.service, os.WNOHANG):
            self.service = None
            raise Failed('the sync service ended by itself')


class Database:
    """Reads a SQLite graph without ge, only to compare."""

    def __init__(self, graph):
        self.graph = graph
        path = pathlib.Path(graph, 'graph.sqlite3').resolve()
        # Not mode=ro: the SQLite of macOS then can't open a database in WAL mode
        # that no other program has open.
        self.connection = sqlite3.connect(f'{path.as_uri()}?mode=rw', uri=True, timeout=60)
        self.connection.execute('PRAGMA query_only = ON')

    def __enter__(self):
        return self

    def __exit__(self, *_):
        self.connection.close()

    def rows(self, sql):
        return self.connection.execute(sql).fetchall()

    def value(self, sql):
        return self.rows(sql)[0][0]

    def state(self):
        """What two devices of a graph have in common, in parts."""
        return {
            'changes': set(self.rows('SELECT id FROM change WHERE state = 3')),
            'edges': set(self.rows('SELECT DISTINCT s, l, o FROM edge')),
            'nodes': set(self.rows('SELECT DISTINCT n FROM node')),
            'times': set(self.rows('SELECT * FROM node_time')),
            'data': set(self.rows('SELECT DISTINCT n, hash, size FROM data')),
        }

    def named_files(self):
        return {h for h, in self.rows(
            'SELECT DISTINCT hash FROM data WHERE hash IS NOT NULL AND inline IS NULL')}

    def file(self, digest):
        name = digest.hex()
        return os.path.join(self.graph, 'blobs', name[:2], name)

    def absent_files(self):
        return sum(not os.path.exists(self.file(h)) for h in self.named_files())

    def is_settled(self):
        """Whether nothing waits to be sent or read."""
        waiting = self.value('SELECT count(*) FROM change WHERE not_sent = 1 OR state IN (0, 1, 2)')
        doing = self.value(
            "SELECT count(*) FROM sync_state WHERE key IN ('repair', 'first_sync_pending',"
            " 'joining_total', 'merge_remote') AND value IS NOT NULL")
        return not (waiting or doing)


class Rehearsal:
    def __init__(self, options):
        self.options = options
        self.steps = 7 if options.local else 11
        self.source_path = os.path.realpath(options.source)
        self.failures = 0
        self.checks = 0
        self.step_number = 0
        self.step_name = 'the preparation'
        self.times = []
        self.memory = 0

    # -- what is printed: only numbers and fixed words

    def say(self, text):
        self.last_said = time.monotonic()
        print(text, flush=True)

    def progress(self, text):
        """Said once a minute, so that a long step isn't taken for a stopped one."""
        if time.monotonic() - self.last_said > 60:
            self.say(f'  … {text}')

    def check(self, name, passed, detail=''):
        self.checks += 1
        self.failures += not passed
        self.say(f'  {"ok    " if passed else "FAILED"} {name}{": " + detail if detail else ""}')
        self.programs.log(f'check {"passed" if passed else "FAILED"}: {name}: {detail}')
        return passed

    def must(self, result, name):
        """A run of a program without which there is no next step."""
        if result.codes:
            self.say(f'  codes in what it said: {result.codes_text()}')
        self.memory = max(self.memory, result.memory)
        if not self.check(name, result.status == 0, f'exit status {result.status}'):
            raise Failed('the steps after this one need it')

    @contextlib.contextmanager
    def step(self, name):
        self.step_number += 1
        self.step_name = name
        self.say(f'\n{self.step_number}/{self.steps} {name}')
        self.programs.log(f'STEP {self.step_number}: {name}')
        began = time.monotonic()
        yield
        seconds = time.monotonic() - began
        self.times.append((name, seconds))
        self.say(f'  {seconds:.1f} s')

    def prepare(self):
        options, source = self.options, self.source_path
        for path in [options.ge] + [options.graph_syncd] * (not options.local):
            if not (path and os.path.isfile(path) and os.access(path, os.X_OK)):
                sys.exit('--ge, and --graph-syncd without --local, have to name programs')
        if not os.path.isfile(os.path.join(source, ORIGIN + '.json')) or os.path.exists(
                os.path.join(source, 'graph.sqlite3')):
            sys.exit('the source is no graph of node files')
        # reading them would download them, without a question and all at once
        evicted = sum(
            os.stat(entry.path).st_flags & SF_DATALESS != 0 for entry in os.scandir(source)
            if entry.is_file()) if sys.platform == 'darwin' else 0
        if evicted:
            sys.exit(
                f'files whose content is only in iCloud or with another service: {evicted:,}\n'
                'Select them in Finder and choose Download Now in their menu, or for iCloud:\n'
                f'find -H {shlex.quote(source)} -maxdepth 1 -flags +dataless'
                " -exec brctl download {} \\;")
        work = os.path.realpath(options.work or tempfile.mkdtemp(prefix='migration-rehearsal-'))
        if os.path.commonpath([work, source]) in (work, source):
            sys.exit('the source and the new directory have to be outside of each other')
        if os.path.lexists(work) and (not os.path.isdir(work) or os.listdir(work)):
            sys.exit('something is in the new directory already')
        # keys, contents and names will be there
        os.umask(0o077)
        os.makedirs(work, exist_ok=True)
        os.chmod(work, 0o700)
        self.work = work
        self.programs = Programs(options, work)
        for number in (signal.SIGINT, signal.SIGTERM, signal.SIGHUP):
            signal.signal(number, self.programs.on_signal)
        self.say(f'The rehearsal is in {work}')
        self.say(f'What the programs say is in {self.programs.log_path}')
        self.say('That log is private: it can have names and contents of the graph')
        files = tree_files(source).items()
        node_bytes = sum(size for name, (_, size, _) in files if name.endswith('.json'))
        data_bytes = sum(size for name, (_, size, _) in files if not name.endswith('.json'))
        needed = (3 if options.local else 7) * data_bytes + 30 * node_bytes + 10**9
        free = shutil.disk_usage(work).free
        self.say(f'free space: {free / 1e9:.1f} GB, needed: up to {needed / 1e9:.1f} GB')
        if free < needed:
            raise Failed('there is too little free space')

    def listings(self, device, graph, ids, **options):
        """What ls shows at each of these nodes."""
        ids = sorted(ids)
        chunks = [ids[i:i + 50] for i in range(0, len(ids), 50)]

        def one(chunk):
            result = device.ge(
                graph, '-e', '\n'.join(f'at @{n} {{nid; ls}}' for n in chunk),
                logs_output=False, **options)
            if result.status != 0:
                raise Failed('ge could not list nodes')
            listed = parse_listings(result.out.decode())
            if set(listed) != set(chunk):
                raise Failed('ge did not list every node that it was asked for')
            return listed

        found = {}
        with concurrent.futures.ThreadPoolExecutor(self.options.jobs) as pool:
            futures = [pool.submit(one, chunk) for chunk in chunks]
            try:
                for f in concurrent.futures.as_completed(futures):
                    found.update(f.result())
                    self.progress(f'{len(found):,} of {len(ids):,} nodes listed')
            except BaseException:
                for f in futures:
                    f.cancel()
                self.programs.end_all()
                raise
        return found

    def listings_of_all(self, device, graph, ids):
        """Also of the nodes that they lead to, but for a SQLite graph's own."""
        listed = {}
        ids = set(ids) | {HTTPS}
        while ids:
            listed.update(self.listings(device, graph, ids))
            ids = {link.to for n in ids for link in listed[n]} - set(listed) - self.own_nodes
        return listed

    def rehearse(self):
        shared = json.loads((SHARED / 'system-nodes.json').read_text())
        self.system = {n for s, _, o in SYSTEM_EDGES for n in (s, o)}
        self.system_names = {n['name'] for n in shared['nodes']}
        self.own_nodes = {
            n['id'] for part in (
                shared['nodes'], shared['plainLabels'],
                [n['description'] for n in shared['nodes'] if 'description' in n])
            for n in part} - self.system
        one = self.one = Device(self.programs, 'device-1')
        two = self.two = Device(self.programs, 'device-2')
        self.old = os.path.join(self.work, 'node-files')

        with self.step('read the source and clone it'):
            self.source = Source(self.source_path)
            self.say(
                f'  {len(self.source.outgoing):,} nodes, {self.source.edge_count:,} edges, '
                f'{len(self.source.data):,} data files, {self.source.data_bytes:,} bytes of data')
            # ge adds system nodes to a graph that lacks some, so it only gets the clone
            cp = self.programs.run(
                ['/bin/cp', '-cRp', self.source_path, self.old], one.home)
            self.must(cp, 'the clone was made')
            self.check('the clone has the same files', tree_files(self.old) == self.source.files)
            if self.options.without_missing_data:
                self.forget_missing_data()
            self.cloned = tree_files(self.old)
        with self.step('look for damage (fsck)'):
            fsck = one.ge(self.old, '-e', 'fsck', on_node_files=True)
            self.must(fsck, 'fsck ran')
            self.check('fsck found no damage', b'no damage found' in fsck.out + fsck.err)
        with self.step('import the node files'):
            self.import_node_files()
        with self.step('check the types (check-types)'):
            result = one.ge(one.graph, '-e', 'check-types')
            self.must(result, 'check-types ran')
            counts = re.findall(r'^(\d+) files? ', result.out.decode(), re.MULTILINE)[-3:]
            for words, count in zip((
                    'files whose type their data contradicts', 'not checked, not on this device',
                    'not checked, in conflict'), counts):
                self.say(f'  {words}: {int(count):,}')
            self.check('check-types could read every file',
                       counts[1:] == ['0', '0'] and not result.codes)
        with self.step('compare what ge lists of every node'):
            self.compare_listings()
        with self.step('back up the local graph'):
            self.back_up(one.graph, 'backup-1')
        if not self.options.local:
            with self.step('sync it with a bucket (ge sync add)'):
                self.begin_to_sync()
            with self.step('join from a second device (ge sync join)'):
                self.join()
            with self.step('edit on both devices'):
                self.edit_on_both()
            with self.step('back up the synced graph and put that back'):
                self.restore()
        with self.step('look whether the source is unchanged'):
            for device in (one, two):
                if device.service:
                    device.stop_service()
            self.check_source()

    def forget_missing_data(self):
        """Takes the hashes of data that isn't there out of the clone, which are
        all that the import asks about."""
        def is_hash(label):
            return re.fullmatch('[0-9a-fA-F]{128}', label)

        def forget(n, side, others):
            path = os.path.join(self.old, n + '.json')
            with open(path, encoding='utf-8') as f:
                node = json.load(f)
            node[side] = [
                c for c in node[side] if not (is_hash(c['t']) and c['n'] in others)]
            # not written through a link, which leads to the source also in the clone
            with open(path + '.new', 'w', encoding='utf-8') as f:
                json.dump(node, f)
            os.replace(path + '.new', path)

        missing = {
            n for t, n in self.source.outgoing.get(FILE_HASHES, [])
            if is_hash(t) and n in self.source.outgoing and n + '.data' not in self.source.files}
        if missing:
            forget(FILE_HASHES, 'outgoing', missing)
        for n in missing:
            forget(n, 'incoming', {FILE_HASHES})
        self.say(f'  {len(missing):,} nodes with a hash but no data file, rehearsed without data')

    def import_node_files(self):
        result = self.one.ge(
            '--import-node-files', self.old, self.one.graph,
            *(['--cut-future-times'] if self.options.cut_future_times else []),
            '-e', 'nid', on_node_files=True)
        if result.status and b" wasn't imported. In a terminal, the import asks" in result.err:
            self.explain_refusal(result.err.decode(errors='replace'))
            raise Refused
        self.must(result, 'the import ran')
        text = result.err.decode(errors='replace')
        details = pathlib.Path(f'{self.one.graph}.import.txt')
        if details.exists():
            text += details.read_text()
        for words, pattern in (
                ('nodes imported', r'^imported (\d+) node'),
                ('edges imported', r'^imported \d+ nodes?, (\d+) edge'),
                ('data values imported', r'^imported .* and (\d+) data value'),
                ('empty dates left out', r'^- (\d+) nodes? left out, of the tree of dates'),
                ('times of left out nodes', r'^- (\d+) times? left out'),
                ('links to dates and hashes left out', r'^- (\d+) links? left out from'),
                ('links that became one', r'^- (\d+) links? became one'),
                ('data files with attributes of the user', r'^- (\d+) data files? with Finder')):
            if found := re.search(pattern, text, re.MULTILINE):
                self.say(f'  {words}: {int(found[1]):,}')
        size, files = tree_size(self.one.graph)
        self.say(f'  the new graph has {size:,} bytes in {files:,} files; the import took '
                 f'{result.seconds:.1f} s and {result.memory / 1e6:,.0f} MB of memory')
        self.check('the import left the node files as they were',
                   tree_files(self.old) == self.cloned)
        self.check_data()

    def explain_refusal(self, text):
        """What the import listed, by kind. The list itself is private."""
        kinds = Counter()
        for line in text.splitlines():
            if found := re.match(r'- (\d+) .*?\(([a-z-]+)\)', line):
                kinds[found[2] if found[2] in CODES else None] += int(found[1])
        self.say('  ge has imported nothing yet. An import in a terminal asks what to do about:')
        for kind, count in sorted(kinds.items(), key=str):
            self.say(f'    {REFUSALS.get(kind, "others")} ({kind}): {count:,}')
        self.say(f'  One of each, with names, is at the end of {self.programs.log_path}')
        self.say('  Your graph is unchanged. A rehearsal compares the new graph with the old one,')
        self.say('  so it needs a graph without these')
        if 'data-file-missing' in kinds:
            self.say('  (--without-missing-data goes on without the data that has no file)')

    def check_data(self):
        """Every data file is in the new graph."""
        with Database(self.one.graph) as db:
            stored = defaultdict(set)
            for n, digest in db.rows('SELECT DISTINCT n, hash FROM data'):
                stored[n].add(digest)
        wrong = [n for n, digest in self.source.data.items() if stored.get(n) != {digest}]
        self.programs.log(f'nodes with other data: {wrong}')
        self.check('every data file has its node, with the same hash', not wrong,
                   f'{len(self.source.data):,} compared, {len(wrong):,} differ')
        self.check_blobs(self.one.graph)
        sample = sorted(self.source.data)[::max(1, len(self.source.data) // 25)]
        differ = 0
        for n in sample:
            shown = self.one.ge(self.one.graph, '-e', f'at @{n} cat', logs_output=False)
            differ += hashlib.sha256(shown.out).digest() != self.source.data[n]
        self.check('ge prints the data of a sample as it was', not differ,
                   f'{len(sample)} compared, {differ} differ')

    def check_blobs(self, graph):
        with Database(graph) as db:
            wrong = sum(
                hashlib.sha256(inline).digest() != digest for digest, inline in
                db.rows('SELECT hash, inline FROM data WHERE inline IS NOT NULL'))
            files = [(h, db.file(h)) for h in sorted(db.named_files())]

        def is_right(file):
            try:
                return file_hash(file[1]) == file[0]
            except OSError:
                return False

        with concurrent.futures.ThreadPoolExecutor(4) as pool:
            for (_, path), right in zip(files, pool.map(is_right, files)):
                if not right:
                    wrong += 1
                    self.programs.log(f'missing or damaged: {path}')
        self.check('every blob is there and has the hash that names it', not wrong,
                   f'{len(files):,} files, {wrong:,} wrong')

    def compare_listings(self):
        kept = set(self.source.outgoing) - self.source.left_out.keys()
        began = time.monotonic()
        old = self.listings(self.one, self.old, kept, on_node_files=True)
        self.say(f'  listed the node files in {time.monotonic() - began:.1f} s')
        began = time.monotonic()
        new = self.new_listings = self.listings_of_all(self.one, self.one.graph, kept)
        self.say(f'  listed the new graph in {time.monotonic() - began:.1f} s')
        if self.programs.killed_by_system:
            self.say('  runs of ge that macOS ended and that were repeated: '
                     f'{self.programs.killed_by_system}')
        differences = Differences(self, old, new)
        differences.find()
        self.say(f'  links compared: {differences.compared:,}')
        for kind, count in sorted(differences.known.items()):
            self.say(f'  known difference, {kind}: {count:,}')
        for kind, count in sorted(differences.unexplained.items()):
            self.say(f'  UNEXPLAINED, {kind}: {count:,}')
        differences.compare_members()
        self.check('every difference is a known one', not differences.unexplained,
                   f'{sum(differences.unexplained.values()):,} unexplained')

    def back_up(self, graph, name):
        target = os.path.join(self.work, name)
        result = self.one.ge('backup', graph, target)
        self.must(result, 'the backup was made')
        size, files = tree_size(target)
        self.say(f'  {size:,} bytes in {files:,} files, in {result.seconds:.1f} s')
        with Database(graph) as original, Database(target) as copy:
            self.check('the backup holds the same', original.state() == copy.state())
        self.check_blobs(target)
        return target

    def begin_to_sync(self):
        one = self.one
        bucket = os.path.join(self.work, 'bucket')
        os.makedirs(bucket)
        self.remote = [
            '--endpoint', pathlib.Path(bucket).as_uri(), '--bucket', 'b', '--prefix', 'p']
        self.must(one.ge('sync', 'add', one.graph, *self.remote), 'ge sync add ran')
        one.start_service()
        self.wait_until_same([one.graph])
        size, files = tree_size(bucket)
        self.say(f'  the bucket has {size:,} bytes in {files:,} files')
        self.check_status(one, one.graph)

    def join(self):
        one, two = self.one, self.two
        with Database(one.graph) as db:
            graph_id = db.value("SELECT value FROM meta WHERE key = 'graph_id'")
        # as the iCloud Keychain would bring the key
        shutil.copyfile(one.keys, two.keys)
        two.start_service()
        result = two.ge('sync', 'join', two.graph, graph_id.hex(), *self.remote)
        self.must(result, 'ge sync join ran')
        self.say(f'  the history was read in {result.seconds:.1f} s')
        self.must(two.ge('sync', 'all-files', two.graph, 'on'), 'ge sync all-files on ran')
        self.wait_until_same([one.graph, two.graph])
        self.check_same([one.graph, two.graph])
        self.check_blobs(two.graph)
        self.compare_devices()
        self.check_status(two, two.graph)

    def edit_on_both(self):
        """Edits at the same time, some of which meet."""
        rng = random.Random(1)
        own = self.own_nodes | self.system
        usual = sorted(
            (n, link.raw, link.to) for n, links in self.new_listings.items() for link in links
            if n in self.source.outgoing and link.to in self.source.outgoing
            and not {n, link.to} & own and re.fullmatch('[a-z]+', link.raw))
        chosen = rng.sample(usual, min(20, len(usual)))
        with_data = sorted(set(self.source.data) - own)
        met = rng.sample(with_data, 3) if len(with_data) >= 3 else None
        self.written = {}

        def edit(i, device):
            commands = self.new_things(device, 'early')
            commands.append(f'mk migration-rehearsal-both/x{i}')
            commands += [f'at @{s} rm {label}/@{o}' for s, label, o in chosen[i::4]]
            commands += [f'at @{s} rn {label}/@{o} migration-rehearsal-renamed'
                         for s, label, o in chosen[2 + i::4]]
            if met:
                commands.append(f'at @{met[0]} sd @{met[1 + i]}')
            return device.ge(device.graph, '-e', '\n'.join(commands))

        devices = [self.one, self.two]
        with concurrent.futures.ThreadPoolExecutor(2) as pool:
            results = list(pool.map(edit, range(2), devices))
        for result in results:
            self.must(result, 'the edits of a device were made')
        graphs = [d.graph for d in devices]
        # the first device downloads new files only when they are asked for
        self.wait_until_same(graphs, with_files=[self.two.graph])
        self.check_same(graphs)
        self.check_arrived(devices, graphs)
        for device in devices:
            listed = self.listings(device, device.graph, {s for s, _, _ in chosen})
            links = {(s, link.raw, link.to) for s in listed for link in listed[s]}
            done = sum(link not in links for link in chosen)
            new = sum((s, 'migration-rehearsal-renamed', o) in links
                      for i in (2, 3) for s, _, o in chosen[i::4])
            self.check('the links that were removed and renamed are so',
                       done == len(chosen) and new == len(chosen[2::4]) + len(chosen[3::4]),
                       f'{done} of {len(chosen)} gone, {new} renamed')
        with Database(self.two.graph) as db:
            conflicts = len(db.rows('SELECT n FROM data GROUP BY n HAVING count(DISTINCT hash) > 1'))
        self.say(f'  nodes whose data is in conflict, as intended: {conflicts}')
        self.check_blobs(self.two.graph)
        self.compare_devices()

    def new_things(self, device, when):
        """The commands for a note, a tag and new files."""
        name = f'migration-rehearsal-{device.name}-{when}'
        directory = os.path.join(device.home, f'{name}-files')
        os.makedirs(directory)
        rng = random.Random(name)
        files = {f'file {i}.txt': f'{name} {i}\n'.encode() * 5 for i in range(20)}
        files['large.bin'] = b'\x00\x01' + rng.randbytes(20_000_000)
        files[unicodedata.normalize('NFD', 'é.png')] = HEADS['png'] + rng.randbytes(50_000)
        for file, data in files.items():
            pathlib.Path(directory, file).write_bytes(data)
            self.written[f'"{name}-files"/"{nfc(file)}"'] = data
        self.written[f'{name}/note'] = f'a note of {name}'.encode()
        return [
            f'mk {name}', f'at {name} text note a note of {name}',
            f'tag #migration-rehearsal {name}', f':i {directory}']

    def check_arrived(self, devices, graphs):
        """The new notes and files are in each graph, with their contents."""
        for device, graph in zip(devices, graphs):
            right = sum(
                device.ge(graph, '-e', f'at {path} cat', logs_output=False).out == data
                for path, data in self.written.items())
            self.check('the new notes and files are there', right == len(self.written),
                       f'{right} of {len(self.written)}')

    def restore(self):
        one, two = self.one, self.two
        backup = self.back_up(one.graph, 'backup-2')
        # edits after the backup, which only the old directory has, and others that
        # it never sees
        one.stop_service()
        for device in (one, two):
            self.must(
                device.ge(device.graph, '-e', '\n'.join(self.new_things(device, 'late'))),
                'edits after the backup were made')
        with Database(one.graph) as db:
            waiting = db.value('SELECT count(*) FROM change WHERE not_sent = 1')
        self.check('some edits are only in the old directory', waiting > 0, f'{waiting} changes')
        # the steps that ge backup prints
        old = one.graph + '.old'
        for source, target in ((one.graph, old), (backup, one.graph)):
            if os.path.lexists(target):
                raise Failed('something is where a graph is to be moved')
            os.rename(source, target)
        self.must(one.ge('sync', 'add', one.graph), 'ge sync add of the backup ran')
        self.must(one.ge('sync', 'add', old), 'ge sync add of the old directory ran')
        one.start_service()
        graphs = [one.graph, two.graph, old]
        # the backup has all files that were there then, and downloads later ones
        # when they are asked for
        self.wait_until_same(graphs, with_files=[two.graph])
        self.check_same(graphs)
        self.check_arrived([one, two, one], graphs)
        self.compare_devices()
        for device, graph in ((one, one.graph), (one, old), (two, two.graph)):
            self.check_status(device, graph)

    def wait_until_same(self, graphs, with_files=None):
        """Wait until everything is sent, and all have the same changes, and files."""
        began = last_progress = time.monotonic()
        seen = None
        while True:
            for device in (self.one, self.two):
                if device.service:
                    device.check_service()
            settled, changes, absent = True, [], 0
            for graph in graphs:
                with Database(graph) as db:
                    settled = db.is_settled() and settled
                    changes.append(frozenset(db.rows('SELECT id FROM change WHERE state = 3')))
                    if graph in (with_files or graphs):
                        absent += db.absent_files()
            if settled and len(set(changes)) == 1 and not absent:
                break
            in_bucket = tree_size(os.path.join(self.work, 'bucket'))
            self.progress(f'{in_bucket[1]:,} files in the bucket, {absent:,} to be downloaded')
            now = (settled, changes, absent, in_bucket)
            if now != seen:
                seen, last_progress = now, time.monotonic()
            if time.monotonic() - last_progress > self.options.patience:
                self.check('everything was sent and received', False,
                           f'no progress for {self.options.patience} s, {absent:,} files absent')
                raise Failed('the steps after this one need it')
            time.sleep(1)
        self.check('everything was sent and received', True,
                   f'{len(changes[0]):,} changes, after {time.monotonic() - began:.1f} s')

    def check_same(self, graphs):
        states = []
        for graph in graphs:
            with Database(graph) as db:
                states.append(db.state())
        for part, first in states[0].items():
            differ = sum(len(first ^ other[part]) for other in states[1:])
            self.check(f'the {part} are the same in all {len(graphs)} graphs', not differ,
                       f'{len(first):,}, {differ:,} differ')

    def compare_devices(self):
        """What ge lists is the same on both devices."""
        with Database(self.one.graph) as db:
            nodes = {n for n, in db.rows('SELECT DISTINCT n FROM node')}
            labels = {n for n, in db.rows(
                "SELECT DISTINCT o FROM edge WHERE s = 'zYrd5il95iVo'")}
        ids = nodes - labels - self.own_nodes
        shown = [
            {n: sorted(link.shown() for link in links)
             for n, links in self.listings(d, d.graph, ids).items()}
            for d in (self.one, self.two)]
        differ = [n for n in ids if shown[0][n] != shown[1][n]]
        self.programs.log(f'nodes with other listings on the second device: {differ}')
        self.check('ge lists the same on both devices', not differ,
                   f'{len(ids):,} nodes, {len(differ):,} differ')

    def check_status(self, device, graph):
        result = device.ge('sync', 'status', graph)
        if result.codes:
            self.say(f'  codes in what it said: {result.codes_text()}')
        text = result.out.decode(errors='replace')
        problems = len(re.findall(r'^\s*problem:', text, re.MULTILINE))
        self.check('ge sync status says that everything is sent, and names no problem',
                   result.status == 0 and not problems and ', everything is sent' in text,
                   f'{problems} problems')

    def check_source(self):
        now, before = tree_files(self.source_path), self.source.files
        differ = sum(now.get(name) != before.get(name) for name in now.keys() | before.keys())
        node_files = self.source.node_files()
        changed = 0
        for name, digest in node_files.items():
            try:
                changed += file_hash(os.path.join(self.source_path, name)) != digest
            except OSError:
                changed += 1
        self.check('names, sizes and dates in the source are as before', not differ,
                   f'{len(before):,} files, {differ:,} differ')
        self.check('the node files of the source have the same contents', not changed,
                   f'{len(node_files):,} files, {changed:,} differ')


class Differences:
    """Compares the listings of the node files with those of the new graph.

    What the rules of the import (formalization/import/rules.py) change is worked
    out from the old listings, so all else is unexplained.
    """

    def __init__(self, rehearsal, old, new):
        self.rehearsal, self.old, self.new = rehearsal, old, new
        self.source = rehearsal.source
        self.known = Counter()
        self.unexplained = Counter()
        self.compared = 0

    def wrong(self, kind, *what):
        self.unexplained[kind] += 1
        self.rehearsal.programs.log(f'UNEXPLAINED, {kind}: {what!r}')

    def find(self):
        self.read_structure()
        expected, expected_urls = self.expected_links()
        actual, actual_urls, typed = self.actual_links(expected)
        for url in expected_urls ^ actual_urls:
            self.wrong('an imported URL that only one graph has', url)
        for key in expected.keys() - actual.keys():
            self.wrong('a link that the new graph lacks', key)
        tags = self.expected_tags(expected)
        for key, new in actual.items():
            old, wanted = expected[key], tags.get(key[2], frozenset())
            self.compared += 1
            if new.tags != wanted:
                self.wrong('other tags than the links give', key, sorted(wanted), sorted(new.tags))
            elif old.tags != wanted:
                self.known['nodes shown with other tags, as intended'] += 1
            if new.time != old.time:
                if old.time == 'recent' or old.time.startswith('in '):
                    self.known['a recent or future time, shown in relation to now'] += 1
                else:
                    self.wrong('another time', key, old.time, new.time)
            if new.marks:
                self.wrong('a mark that node files do not have', key, new.marks)
        for n in set(self.source.data) - typed - self.rehearsal.system:
            self.wrong('a data file without a type', n)
        self.known['links of dates and file hashes, left out'] += sum(
            s in self.source.left_out or o in self.source.left_out
            for s, links in self.source.outgoing.items() for _, o in links)

    def read_structure(self):
        """The tags, lists and types, whose links without a text make members."""
        out, left_out = self.source.outgoing, self.source.left_out
        kept = [(s, t, o) for s, links in out.items() for t, o in links
                if s not in left_out and o not in left_out]
        self.tag_names = defaultdict(set)
        for s, t, o in kept:
            if s == TAGS and o not in NO_TAGS:
                self.tag_names[o].add(nfc(t))
        lists = {o for s, t, o in kept if s == TAGS or t in ('favorites', 'worse')}
        tops = {o for t, o in out.get(MIME_TYPES, []) if t and o != IMPORT_URLS}
        types = {o for n in tops for t, o in out.get(n, []) if t}
        types |= {o for t, o in out.get(FILE_EXTENSIONS, []) if t}
        self.with_members = (lists | types) - {IMPORT_URLS}
        self.read_members(kept)
        self.typed_before = {o for s, t, o in kept if not t and s in types - {IMPORT_URLS}}
        if TAGS in self.with_members:
            for names in self.tag_names.values():
                if '' in names:
                    names.symmetric_difference_update({'', '.'})

    def read_members(self, kept):
        """Which nodes each tag and list has in the node files, by any link."""
        self.holders = {
            'tags': {o for s, _, o in kept if s == TAGS} - NO_TAGS,
            'lists': {o for _, t, o in kept if t in ('favorites', 'worse')}}
        holders = set().union(*self.holders.values())
        self.members, unnamed, named = set(), set(), set()
        for s, t, o in kept:
            if s in holders:
                self.members.add((s, o))
                if not t:
                    unnamed.add((s, o))
                elif t not in ('favorites', 'worse', 'description') and s != TAGS:
                    named.add((s, o))
        # The import adds a member link beside these ("Tags through a named edge").
        self.to_be_added = {(s, o) for s, o in named - unnamed if s != IMPORT_URLS}
        self.excepted = self.members - self.to_be_added - {
            (s, o) for s, o in unnamed if s != IMPORT_URLS}

    def compare_members(self):
        """Whether each node has the tags, and is in the lists, that it was."""
        r = self.rehearsal
        after = {(s, link.to) for s, links in self.new.items() for link in links
                 if link.label == MEMBER}
        r.say('  member links added beside links with a label: '
              f'{len(self.to_be_added & after):,} of {len(self.to_be_added):,}')
        new_holders = {
            'tags': {link.to for link in self.new[TAGS]} - NO_TAGS,
            'lists': {link.to for links in self.new.values() for link in links
                      if link.label in ('favorites', 'worse')}}
        for kind, holders in self.holders.items():
            old = {pair for pair in self.members if pair[0] in holders}
            new = {pair for pair in after if pair[0] in new_holders[kind]}
            lost, gained = old - new, new - old
            r.programs.log(f'{kind}: lost {sorted(lost)!r}, gained {sorted(gained)!r}')
            excepted, typed = lost & self.excepted, gained & self.given_types
            r.say(f'  {kind}: {len(old):,} memberships before, {len(new):,} after; only before, '
                  f'as intended: {len(excepted):,}; only after, from types: {len(typed):,}')
            r.check(f'every node has the same {kind}' if kind == 'tags' else
                    f'every node is in the same {kind}', lost == excepted and gained == typed,
                    f'{len(lost - excepted):,} only before, {len(gained - typed):,} only after')

    def expected_links(self):
        """The old links as the new graph should have them."""
        expected, urls = {}, set()
        for s, links in self.old.items():
            for link in links:
                if link.to in self.source.left_out:
                    continue
                written = unquoted(link.raw)
                if s == IMPORT_URLS:
                    host, rest = re.fullmatch(
                        r'https?://([^/?#]+)/?(.*)', written, re.IGNORECASE | re.DOTALL).groups()
                    key = (nfc(host.lower()), nfc(rest), link.to)
                    self.known['imported URLs, now under their domains'] += 1
                    self.known['links that became one with another'] += key in urls
                    urls.add(key)
                    continue
                label = link.label
                self.known['labels that are now in NFC'] += label != written
                if not label and s in self.with_members:
                    label = MEMBER
                    self.known['links without a text, now with the member label'] += 1
                key = (s, label, link.to)
                self.known['links that became one with another'] += key in expected
                expected[key] = link
                if (s, link.to) in self.to_be_added:
                    expected[s, MEMBER, link.to] = link
        return expected, urls

    def actual_links(self, expected):
        """Those that are expected, the imported URLs, and the nodes with a type."""
        r = self.rehearsal
        actual, urls, typed, perhaps_typed = {}, set(), set(self.typed_before), set()
        hosts = {link.to: link.label for link in self.new[HTTPS]}
        # the nodes under mime-types and file-extensions
        tops = {link.to for link in self.new[MIME_TYPES]}
        types = {link.to for n in tops for link in self.new[n]}
        types |= {link.to for link in self.new[FILE_EXTENSIONS]}
        self.type_members, self.given_types = set(), set()
        for s, links in self.new.items():
            for link in links:
                label = link.label
                if label is None:
                    # ls shows no text of more than 64 KiB
                    label = nfc(r.one.ge(
                        r.one.graph, '-e', f'at {link.raw[1:]} cat',
                        logs_output=False).out.decode())
                    if len(label.encode()) <= TOO_LONG:
                        self.wrong('a label without its text', s, link.raw)
                    self.known['labels that are too long to be shown'] += 1
                elif link.has_id:
                    self.known['labels shown with an id, since several have the text'] += 1
                key = (s, label, link.to)
                if s in types and label == MEMBER:
                    self.type_members.add((s, link.to))
                if key in expected:
                    actual[key] = link
                    if (s, link.to) in self.type_members & self.to_be_added:
                        # added for the tag, for the type or for both
                        perhaps_typed.add(link.to)
                elif s in hosts:
                    urls.add((hosts[s], label, link.to))
                elif s == HTTPS or (s == IMPORT_URLS and link.to == HTTPS):
                    self.known['links of the domains of imported URLs'] += 1
                elif s in r.system and link.to in r.own_nodes and label in r.system_names:
                    self.known['links to the system nodes that only a SQLite graph has'] += 1
                elif (s, link.to) in self.type_members and link.to in self.source.data \
                        and link.to not in typed:
                    typed.add(link.to)
                    self.given_types.add((s, link.to))
                    self.known['files that the import gave a type'] += 1
                elif s in {MIME_TYPES, FILE_EXTENSIONS} | tops | types \
                        and link.to in tops | types and label != MEMBER:
                    self.known['names and kinds of types'] += 1
                else:
                    self.wrong('a link that only the new graph has', key)
        return actual, urls, typed | perhaps_typed

    def expected_tags(self, expected):
        tags = defaultdict(set)
        members = {(s, o) for s, label, o in expected if label == MEMBER}
        for s, o in members | self.type_members:
            tags[o] |= self.tag_names.get(s, set())
        return tags


def rehearse(options):
    r = Rehearsal(options)
    status = 1
    try:
        r.prepare()
        r.rehearse()
        status = 1 if r.failures else 0
    except Stopped as stop:
        r.say(f'\nSTOPPED by signal {stop.args[0]} in the step: {r.step_name}')
        status = 130
    except Refused:
        r.say('\nNOT IMPORTED YET: see to the list above first. No check has failed because of it')
    except Failed as failure:
        r.failures += 1
        r.say(f'\nCOULD NOT GO ON in the step: {r.step_name}: {failure}')
    except Exception as error:
        # its message can hold what the graph has
        r.failures += 1
        r.programs.log(traceback.format_exc())
        r.say(f'\nCOULD NOT GO ON in the step: {r.step_name}: {type(error).__name__} in this '
              'script; the log has the rest')
    finally:
        if hasattr(r, 'programs'):
            if ended := r.programs.end_all():
                r.say(f'ended the {ended} programs that still ran')
    if status == 130:
        r.say('The source was only read. This run did not look again whether it is unchanged')
    elif status and hasattr(r, 'source') and r.step_number < r.steps:
        r.check_source()
    r.say('')
    for name, seconds in r.times:
        r.say(f'{seconds:9.1f} s  {name}')
    if r.memory:
        r.say(f'the most memory that ge took: {r.memory / 1e6:,.0f} MB')
    r.say(f'{r.checks} checks, {r.failures} failures')
    if options.local and not status:
        r.say(f'The new graph is {r.one.graph}. The Mac app can open it: it is not')
        r.say('set up to sync, so this needs no key. Opening it may add system nodes to it')
    r.say(f'Everything is still in {r.work}: look at it, and then delete it')
    return status


def main():
    parser = argparse.ArgumentParser(
        description=__doc__, formatter_class=argparse.RawDescriptionHelpFormatter)
    commands = parser.add_subparsers(dest='command', required=True)
    g = commands.add_parser('generate', help='make a graph of node files')
    g.add_argument('directory', help='where nothing is yet')
    g.add_argument('--size', choices=SIZES, default='small')
    g.add_argument('--seed', type=int, default=1)
    g.add_argument('--nodes', type=int, help='instead of those of the size')
    g.add_argument('--data-bytes', type=int, help='instead of those of the size')
    g.add_argument('--obstacles', action='store_true',
                   help='with links and files that stop the import until they are moved or removed')
    r = commands.add_parser('rehearse', help='go through the migration of a graph')
    r.add_argument('source', help='a graph of node files, which is only read')
    r.add_argument('work', nargs='?', help='a missing or empty directory')
    r.add_argument('--ge', required=True, type=os.path.abspath, help='the program ge')
    r.add_argument('--graph-syncd', type=os.path.abspath,
                   help='graph-syncd.app/Contents/MacOS/graph-syncd')
    r.add_argument('--local', action='store_true',
                   help='only the import, its checks and a backup, without syncing')
    r.add_argument('--cut-future-times', action='store_true',
                   help='give this option to the import too')
    r.add_argument('--without-missing-data', action='store_true',
                   help='go on if nodes with a hash have no data file, such as after sd ^deleted')
    r.add_argument('--jobs', type=int, default=4, help='runs of ge at once for listings')
    r.add_argument('--patience', type=int, default=600,
                   help='seconds without progress of syncing after which it has failed')
    options = parser.parse_args()
    return {'generate': generate, 'rehearse': rehearse}[options.command](options)


if __name__ == '__main__':
    sys.exit(main())
