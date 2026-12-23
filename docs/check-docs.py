#!/usr/bin/env python3
"""Check the storage and sync docs. Run before committing any change to them.

    python3 docs/check-docs.py

Checks that:
- each open question and each agent choice has exactly one entry, with the
  fields every entry needs;
- every [OPEN: slug] and [AGENT CHOICE: slug] marker has an entry, and every
  entry has at least one marker in the text;
- no slug listed as resolved in the decision log's index is still used;
- the text has no dated change notes or old decision codes;
- each section named by a "Rule:" pointer in the decision log is a heading of its chapter;
- every relative link resolves, including its #section anchor.

Prints the counts of open questions per group and of agent choices. Exits
with status 1 if anything fails.
"""
import collections
import glob
import os
import re
import sys

DOCS = os.path.dirname(os.path.abspath(__file__))
# The specification: an entry page and a directory of chapter files.
SPEC = ['storage-sync-next.md', 'storage-sync-next/*.md']
LOG = 'storage-sync-decisions.md'
# Files whose links are checked. The drafts are not updated, so their own
# links are not checked; links into them are.
LINKED = SPEC + [LOG, 'storage-sync-verification.md', 'CLAUDE.md', 'archive/storage-sync.md']

OPEN_FIELDS = ['Question', 'The text assumes', 'Details']
CHOICE_FIELDS = ['Chosen', 'Instead of', 'Why', 'To change it later',
                 'Details']
MARKER = re.compile(r'\[(OPEN|AGENT CHOICE): ([^\]]+)\]')
# Change notes and decision codes belong in the log and the commit messages.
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


# The specification: the text, and the two lists, each in its own file.
spec_files = expand(SPEC)
if not spec_files:
    sys.exit('no specification found')
LISTS = {'open-questions.md': 'opens', 'choices-made-by-agents.md': 'choices'}
body, opens, choices = [], [], []
for path in spec_files:
    part = {'opens': opens, 'choices': choices}.get(
        LISTS.get(os.path.basename(path)), body)
    for n, line in lines_outside_code(open(path).read()):
        part.append((rel(path), n, line))
if not opens or not choices:
    error('the open questions or the agent choices file is missing')


def entries(lines, level, fields):
    """Parse entries headed by `level` hashes; return {slug: (where, group)}."""
    found = collections.OrderedDict()
    group, slug = None, None
    have = set()

    def finish():
        if slug is not None:
            missing = [f for f in fields if f not in have]
            if missing:
                error('%s: entry %s lacks %s' % (found[slug][0], slug,
                                                  ', '.join(missing)))

    for path, n, line in lines:
        if level == 3 and line.startswith('## '):
            finish()
            slug = None
            group = line[3:].strip()
            continue
        m = re.match(r'^%s ([^#\s]\S*)\s*$' % ('#' * level), line)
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


open_entries = entries(opens, 3, OPEN_FIELDS)
choice_entries = entries(choices, 2, CHOICE_FIELDS)
for s in set(open_entries) & set(choice_entries):
    error('%s is both an open question and an agent choice' % s)

marked = {'OPEN': collections.defaultdict(list),
          'AGENT CHOICE': collections.defaultdict(list)}
for path, n, line in body:
    # Markers and codes inside `inline code` are examples, not markers.
    line = re.sub(r'`[^`]*`', '``', line)
    for m in MARKER.finditer(line):
        for s in m.group(2).split(','):
            marked[m.group(1)][s.strip()].append('%s:%d' % (path, n))
    for m in LEFTOVER.finditer(line):
        error('%s:%d: change note or decision code %r in the text'
              % (path, n, m.group(0)))
for path, n, line in opens + choices:
    for m in MARKER.finditer(line):
        error('%s:%d: marker inside the lists' % (path, n))

for kind, found in (('OPEN', open_entries), ('AGENT CHOICE', choice_entries)):
    for s, where in marked[kind].items():
        if s not in found:
            error('%s: [%s: %s] has no entry' % (where[0], kind, s))
    for s, (where, _) in found.items():
        if s not in marked[kind]:
            error('%s: entry %s has no [%s] marker in the text'
                  % (where, s, kind))

# Slugs of answered questions, listed in the log's index.
log = open(os.path.join(DOCS, LOG)).read()
m = re.search(r'(?ms)^## Answered questions of the specification\n(.*?)(?=^#)',
              log + '\n#')
resolved = set(re.findall(r'(?m)^\| `([^`]+)` \|', m.group(1))) if m else set()
if not m:
    error('%s: no "Answered questions of the specification" section' % LOG)
log_entries = log[:m.start()] if m else log
scan = [(rel(p), open(p).read()) for p in spec_files] + [
    ('CLAUDE.md', open(os.path.join(DOCS, 'CLAUDE.md')).read()),
    (LOG, log_entries)]
for path, text in scan:
    for n, line in lines_outside_code(text):
        for s in resolved:
            # Slugs are named in code spans, markers and anchors; a bare
            # word such as "exports" is ordinary text.
            e = re.escape(s)
            if re.search(r'`%s`|#%s\)|\[(OPEN|AGENT CHOICE):[^\]]*(?<![\w-])%s(?![\w-])'
                         % (e, e, e), line):
                error('%s:%d: answered question %s is still named'
                      % (rel(path), n, s))

# The log's rule pointers: "Rule: [Chapter](file): Section; Section; [Chapter]
# (file): Section." Each section must be a heading of the chapter it follows.
def headings(path):
    return {re.sub(r'^#+ ', '', l).strip()
            for _, l in lines_outside_code(open(path).read())
            if re.match(r'^#{1,6} ', l)}


for n, line in lines_outside_code(log_entries):
    for rule in re.findall(r'Rule: (.*?)(?:\.(?:\s|$)|$)', line):
        chapter = None
        for part in rule.split('; '):
            lm = re.match(r'\[[^\]]*\]\((storage-sync-next/[^)#]+)\)(?:: (.*))?$',
                          part)
            if lm:
                chapter = os.path.join(DOCS, lm.group(1))
                section = lm.group(2)
            else:
                section = part
            if section and chapter and os.path.exists(chapter) \
                    and section not in headings(chapter):
                error('%s:%d: no section "%s" in %s'
                      % (LOG, n, section, rel(chapter)))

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
print('agent choices: %d' % len(choice_entries))
print('links checked: %d' % nlinks)
for e in errors:
    print('ERROR ' + e)
sys.exit(1 if errors else 0)
