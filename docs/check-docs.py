#!/usr/bin/env python3
"""Check the storage and sync docs. Run before committing any change to them.

    python3 docs/check-docs.py              checks the files, and counts
    python3 docs/check-docs.py --choices    lists the choices made by agents

Checks that:
- each open question has exactly one entry, with the fields every entry needs;
- every [OPEN: name] marker has an entry, and every entry has at least one
  marker in the text;
- markers are well formed, no name is used for both an open question and an
  agent choice, and no two names are so alike that one looks misspelled;
- the text has no wording of change notes, such as "used to say", and no old
  decision codes;
- every relative link resolves, including its #section anchor.

Prints the counts of open questions per group and of agent choices. Exits
with status 1 if anything fails.
"""
import collections
import difflib
import glob
import os
import re
import sys

DOCS = os.path.dirname(os.path.abspath(__file__))
# The specification: an entry page and a directory of chapter files.
SPEC = ['storage-sync-next.md', 'storage-sync-next/*.md']
# Files whose links are checked.
LINKED = SPEC + ['storage-sync-formalization.md', 'CLAUDE.md']

OPEN_FIELDS = ['Question', 'The text assumes', 'Details']
NAMES = r'[a-z0-9]+(?:-[a-z0-9]+)*'
MARKER = re.compile(r'\[(OPEN|AGENT CHOICE): (%s(?:, %s)*)\]' % (NAMES, NAMES))
# What is left of a line without its markers has none of these
MALFORMED = re.compile(r'\[\s*OPEN\b|\[\s*(?i:open|agent|choice)\s*:|\bAGENTS?[\s-]*CHOICE|'
                       r'\[\s*(?i:agents?[\s-]*choices?)\s*:')
# Change notes and decision codes belong in the commit messages.
LEFTOVER = re.compile(r'\b(Refined|Reconciled)\b|used to say'
                      r'|\b(D|T|CQ|OQ|GQ)\d{1,2}\b')

errors = []


def error(msg):
    errors.append(msg)


def expand(patterns):
    out = []
    for p in patterns:
        out += sorted(glob.glob(os.path.join(DOCS, p)))
    return out


def lines_outside_code(text):
    """Yield (line number, line) for lines outside fenced code blocks."""
    fence = False
    for n, line in enumerate(text.split('\n'), 1):
        if line.startswith('```'):
            fence = not fence
            continue
        if not fence:
            yield n, line


def anchor(heading):
    """The anchor GitHub gives a heading (without duplicate suffixes)."""
    s = heading.strip().lower()
    s = re.sub(r'[^\w\- ]', '', s)
    return s.replace(' ', '-')


def anchors(path):
    seen = collections.Counter()
    out = set()
    for _, line in lines_outside_code(open(path).read()):
        m = re.match(r'^#{1,6} (.*)$', line)
        if m:
            a = anchor(m.group(1))
            out.add(a if not seen[a] else '%s-%d' % (a, seen[a]))
            seen[a] += 1
    return out


def rel(path):
    return os.path.relpath(path, DOCS)


# The specification: the text, and the list of open questions.
spec_files = expand(SPEC)
if not spec_files:
    sys.exit('no specification found')
body, opens = [], []
for path in spec_files:
    part = opens if os.path.basename(path) == 'open-questions.md' else body
    for n, line in lines_outside_code(open(path).read()):
        part.append((rel(path), n, line))
if not opens:
    error('the file of open questions is missing')


def entries(lines):
    """Parse the open questions; return {slug: (where, group)}."""
    found = collections.OrderedDict()
    group, slug = None, None
    have = set()

    def finish():
        if slug is not None:
            missing = [f for f in OPEN_FIELDS if f not in have]
            if missing:
                error('%s: entry %s lacks %s' % (found[slug][0], slug,
                                                  ', '.join(missing)))

    for path, n, line in lines:
        if line.startswith('## '):
            finish()
            slug = None
            group = line[3:].strip()
            continue
        m = re.match(r'^### ([^#\s]\S*)\s*$', line)
        if m:
            finish()
            slug, have = m.group(1).strip('`'), set()
            where = '%s:%d' % (path, n)
            if slug in found:
                error('%s: entry %s is also at %s' % (where, slug,
                                                       found[slug][0]))
            found[slug] = (where, group)
            continue
        f = re.match(r'^- \*\*([^*]+):\*\*', line)
        if f and slug is not None:
            have.add(f.group(1))
    finish()
    return found


open_entries = entries(opens)
marked = {'OPEN': collections.defaultdict(list),
          'AGENT CHOICE': collections.defaultdict(list)}
for path, n, line in body:
    # Markers and codes inside `inline code` are examples, not markers.
    line = re.sub(r'`[^`]*`', '``', line)
    for m in MARKER.finditer(line):
        for s in m.group(2).split(', '):
            marked[m.group(1)][s].append('%s:%d' % (path, n))
    if MALFORMED.search(MARKER.sub('', line)):
        error('%s:%d: malformed marker' % (path, n))
    for m in LEFTOVER.finditer(line):
        error('%s:%d: change note or decision code %r in the text'
              % (path, n, m.group(0)))
for path, n, line in opens:
    for m in MARKER.finditer(line):
        error('%s:%d: marker inside the open questions' % (path, n))

for s, where in marked['OPEN'].items():
    if s not in open_entries:
        error('%s: [OPEN: %s] has no entry' % (where[0], s))
    if s in marked['AGENT CHOICE']:
        error('%s: %s is also an agent choice, at %s'
              % (where[0], s, marked['AGENT CHOICE'][s][0]))
for s, (where, _) in open_entries.items():
    if s not in marked['OPEN']:
        error('%s: entry %s has no [OPEN] marker in the text' % (where, s))

names = sorted(set(marked['OPEN']) | set(marked['AGENT CHOICE']))
for i, s in enumerate(names):
    for other in difflib.get_close_matches(s, names[i + 1:], 5, 0.88):
        error('%s and %s are nearly the same name: is one misspelled?'
              % (s, other))

if sys.argv[1:] == ['--choices']:
    for s, where in sorted(marked['AGENT CHOICE'].items()):
        print('%s\n    %s' % (s, '\n    '.join(dict.fromkeys(where))))
elif sys.argv[1:]:
    sys.exit(__doc__)

# Links.
anchor_cache = {}
nlinks = 0
for path in expand(LINKED):
    for n, line in lines_outside_code(open(path).read()):
        for m in re.finditer(r'\]\(([^)\s]+)\)', line):
            target = m.group(1)
            if re.match(r'^[a-z]+:', target):
                continue
            nlinks += 1
            file, _, frag = target.partition('#')
            dest = os.path.normpath(os.path.join(os.path.dirname(path), file)) \
                if file else path
            if not os.path.exists(dest):
                error('%s:%d: link to missing %s' % (rel(path), n, target))
                continue
            if frag and dest.endswith('.md'):
                if dest not in anchor_cache:
                    anchor_cache[dest] = anchors(dest)
                if frag not in anchor_cache[dest]:
                    error('%s:%d: no heading for #%s in %s'
                          % (rel(path), n, frag, rel(dest)))

groups = collections.Counter(g for _, g in open_entries.values())
print('open questions: %d' % len(open_entries))
for g, c in groups.items():
    print('  %3d  %s' % (c, g))
print('agent choices: %d' % len(marked['AGENT CHOICE']))
print('links checked: %d' % nlinks)
for e in errors:
    print('ERROR ' + e)
sys.exit(1 if errors else 0)
