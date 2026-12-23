#!/usr/bin/env python3
"""Generate types.json: which media type a content gets, by step 2 of "How a type
is found" in docs/storage-sync-next/imports-types-and-migration.md. The expected
types are written by hand, from the text."""

import json

PLAIN, MARKDOWN, URLS = 'text/plain', 'text/markdown', 'text/uri-list'
BINARY, EMPTY = 'application/octet-stream', 'inode/x-empty'
FENCE = '```'

cases = []


def case(note, content, type, name=None, file=PLAIN):
    raw = content.encode() if isinstance(content, str) else content
    one = {'note': note, 'hex': raw.hex(), 'file': file, 'type': type}
    if name is not None:
        one['name'] = name
    cases.append(one)


# What file(1) names is the type, whatever is in the content.
case('a kind that file names', '# a\n\n- b\n- c\n', 'text/csv', file='text/csv')
case('a kind that file names, with the name of a Markdown file', '{"a": 1}',
     'application/json', name='a.md', file='application/json')

# Text or not
case('empty', '', PLAIN, file=EMPTY)
case('text that file takes for data', 'a ' + chr(0xe9) + ' ' + chr(0x1f600), PLAIN, file=BINARY)
case('U+0000 in text', b'a' + bytes(1) + b'b', BINARY, file=BINARY)
case('no UTF-8', b'caf' + bytes([0xe9]), PLAIN)
case('no UTF-8, with the name of a Markdown file', b'caf' + bytes([0xe9]), PLAIN, name='a.md')

# URLs
case('one URL', 'https://example.com/a', URLS)
case('URLs, blank lines and both line ends', 'https://a.com/x\r\n\n  \nftp://b.com\n', URLS)
case('other schemes', 'git+ssh://host/x', URLS)
case('a URL and text', 'https://example.com is a site', PLAIN)
case('a URL and a line of text', 'https://example.com\na site', PLAIN)
case('a URL after white space', ' https://example.com', PLAIN)
case('no scheme', '://example.com', PLAIN)
case('no ://', 'mailto:a@example.com', PLAIN)
case('only blank lines', '\n \n', PLAIN)
case('URLs with the name of a Markdown file', 'https://example.com', URLS, name='a.md')

# Markdown by its name
case('name', 'hello', MARKDOWN, name='notes.md')
case('name in capitals', 'hello', MARKDOWN, name='README.MD')
case('the long ending', 'hello', MARKDOWN, name='notes.markdown')
case('empty with the name of a Markdown file', '', MARKDOWN, name='notes.md', file=EMPTY)
case('path of a URL', 'hello', MARKDOWN, name='https://example.com/a/notes.md')
case('path of a URL before its query and fragment', 'hello', MARKDOWN,
     name='https://example.com/notes.md?raw=1#top')
case('only the query ends so', 'hello', PLAIN, name='https://example.com/get?f=notes.md')
case('another ending', 'hello', PLAIN, name='notes.md.txt')
case('no dot', 'hello', PLAIN, name='md')

# Markdown by two different signs
case('heading and list', '# Title\n\n- a\n- b\n', MARKDOWN)
case('with CR LF', '# Title\r\n\r\n- a\r\n- b\r\n', MARKDOWN)
case('heading and link', '## Title\n\nsee [this](https://example.com)\n', MARKDOWN)
case('heading and image', '###### Title\n![](a.png)\n', MARKDOWN)
case('bold and numbered list', '**Note**\n\n1. a\n2. b\n', MARKDOWN)
case('list items with lines that belong to them', '**a b**\n* a\n  more\n\n* b\n', MARKDOWN)
case('tasks are a list too', '- [ ] a\n- [x] b\n', MARKDOWN)
case('fence and heading', f'# Use\n\n{FENCE}sh\nls\n{FENCE}\n', MARKDOWN)
case('table and bold', '| a | b |\n|---|:-:|\n| **1** | 2 |\n', MARKDOWN)
case('table without outer bars and a task', 'a | b\n--- | ---\n1 | 2\n\n- [X] c\n', MARKDOWN)

# Text that must stay plain
case('one heading', '# Title\n\nSome text.\n', PLAIN)
case('several headings are one sign', '# a\n## b\n### c\n', PLAIN)
case('one task', '- [ ] a\n', PLAIN)
case('comments of a shell script', '# install\nset -e\n# then run\n./run -a -b\n', PLAIN)
case('a plain list', 'to buy:\n- milk\n- bread\n', PLAIN)
case('a diff', '--- a/x\n+++ b/x\n@@ -1,3 +1,3 @@\n same\n- old one\n- old two\n+ new one\n+ new two\n',
     PLAIN)
case('a mail with quotes', 'On Monday, A wrote:\n> Hello\n> there\n\nHi\n-- \nB\n', PLAIN)
case('no space after #', '#tag\n#other\n\n- a\n- b\n', PLAIN)
case('seven #', '####### a\n\n- a\n- b\n', PLAIN)
case('a # inside a line', 'issue # 1\n\n- a\n- b\n', PLAIN)
case('one item is no list', '# Title\n- a\n', PLAIN)
case('two items with text between them', '# Title\n- a\ntext\n- b\n', PLAIN)
case('two kinds of item', '# Title\n- a\n1. b\n', PLAIN)
case('signs only inside a fence', f'{FENCE}\n# a\n- b\n- c\n{FENCE}\n', PLAIN)
case('a fence that is not closed is no sign', f'# a\n{FENCE}\ntext\n', PLAIN)
case('brackets without a target', '# a\narr[1] (x)\n', PLAIN)
case('stars with spaces', '# a\n2 ** 3 ** 4\n', PLAIN)
case('a line of dashes', '# a\n-----\n', PLAIN)

print(json.dumps({'cases': cases}, indent=1))
