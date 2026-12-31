#!/usr/bin/env python3
"""Finds code that nothing uses any more, or that only tests use:

  scripts/unused.py haskell
  scripts/unused.py swift <index store>...

It prints what isn't in scripts/unused.txt, the list of exceptions with their
reasons, and exits with 1 if there is something, 2 if it can't tell.

It follows the names from what runs (ge, the wasm module; the app, graph-syncd
and what the system calls), and once more from the tests too, so it also finds
code that only unused code uses.

Haskell: from the source, without a build. A name counts as used wherever the
word stands in a definition that is used, even if it means something else there.
So it misses unused code with a common name, but rarely reports what is used.

Swift: from the index that the compiler writes in every debug build anyway. It
needs the stores of all three builds, since each leaves out what is for another
platform: Nodal/GraphKit/.build/out with the tests, and for the app on iOS and on
Mac Catalyst Index.noindex/DataStore in Xcode's derived data.
"""
import collections
import ctypes
import fnmatch
import os
import re
import subprocess
import sys
import traceback
from pathlib import Path

ROOT = Path(__file__).resolve().parent.parent
EXCEPTIONS = ROOT / "scripts/unused.txt"

# What each half of the script finds: where, its name, and whether tests use it.
Found = collections.namedtuple("Found", "path line name by_tests")


def follow(starts, uses):
    """All that the starts lead to. uses(x, seen) are what x leads to; with
    None for x, what is used only because of all that has been seen."""
    seen, todo = set(), list(starts)
    while todo:
        while todo:
            x = todo.pop()
            if x not in seen:
                seen.add(x)
                todo += uses(x, seen)
        todo = [x for x in uses(None, seen) if x not in seen]
    return seen


# ---- Haskell

WORD = re.compile(r"[A-Za-z_][\w']*|[!#$%&*+./<=>?@\\^|~:-]+")
NOT_CODE = re.compile(
    r"""(?P<word>[A-Za-z_][\w']*)
    | \[(?P<quoter>[a-z][\w.']*)\|(?P<quoted>.*?)\|\]
    | "(?:[^"\\]|\\\s+\\|\\.)*"
    | '(?:[^'\\\n]|\\[^\n]{1,8}?)'
    | \{-.*?-\}
    | --+(?![!#$%&*+./<=>?@\\^|~:-])[^\n]*""",
    re.S | re.X,
)
NAME = r"(?:[a-z_][\w']*|\([^\w\s()]+\))"
SIGNATURE = re.compile(rf"({NAME}(?:\s*,\s*{NAME})*)\s*::")
ARGUMENT = r"(?:[\w']+|\([^()]*\))"
INFIX = re.compile(rf"{ARGUMENT}\s*(`\w+`|[!#$%&*+./<=>?\\^|~:-]+)\s*{ARGUMENT}\s*[=|]")
TEST = re.compile(r"(test|spec|unit|prop|scprop|hprop|tasty)_")  # tasty-discover
TYPES = ("data", "newtype", "type", "class", "pattern")


def without_comments(text):
    """The code with its lines, but without comments and strings. What a
    quasi-quotation says stays, since it can name Haskell values."""

    def blank(m):
        if m["word"]:
            return m[0]
        if m["quoter"]:
            return m["quoter"] + " " + m["quoted"].replace("\n", "\n ") + " "
        return " " + m[0].count("\n") * "\n "

    return NOT_CODE.sub(blank, text)


class Block:
    """A declaration at the top level: a signature, an equation, a type, …"""

    def __init__(self, path, line, text):
        self.path, self.line = path, line
        self.words = set(WORD.findall(text))
        self.names = []  # what it defines
        self.parts = set()  # its constructors, fields or methods
        self.needs = None  # for an instance: its class and types. If they are used, it is.
        first = text.split(None, 1)[0]
        self.is_import = first in ("module", "import", "infix", "infixl", "infixr")
        head = re.split(r"\bwhere\b|::|(?<![=<>/~])=(?![=>])", text)[0]
        if first in ("instance", "deriving") or re.match(r"\w+\s+instance\b", text):
            self.needs = set(WORD.findall(head.split("=>")[-1]))
        elif first in TYPES:
            words = WORD.findall(head.split("=>")[-1])
            self.names = [w for w in words if w[0].isupper()][:1]
            self.parts = set(re.findall(r"(?:[=|]|^\s+)\s*([A-Z][\w']*)", text, re.M))
            self.parts |= set(
                re.findall(r"(?:[{,]|^\s)\s*([a-z_][\w']*)\s*(?=,|::)", text, re.M))
        elif m := SIGNATURE.match(text):
            self.names = [n.strip("() \n") for n in m[1].split(",")]
            self.words = set(WORD.findall(text[m.end():]))
        elif (m := INFIX.match(text)) and m[1] not in ("=", "|"):
            self.names = [m[1].strip("`")]
        elif (m := re.match(NAME, text)) and re.search(r"(?<![=<>/])=(?!=)|\|", text):
            self.names = [m[0].strip("()")]
        # What is left (a splice, a foreign import) has no names: it is used.
        self.is_test = any(TEST.match(n) for n in self.names)


def blocks_of(path):
    name = str(path.relative_to(ROOT))
    line, lines = 0, []
    for number, text in enumerate(without_comments(path.read_text()).split("\n"), 1):
        if not text.strip() or text[0] == "#":  # of the preprocessor
            continue
        if text[0] in " \t)]}|" or re.match(r"where\b", text):
            lines.append(text)
            continue
        if line:
            yield Block(name, line, "\n".join(lines))
        line, lines = number, [text]
    if line:
        yield Block(name, line, "\n".join(lines))


def haskell():
    all_blocks = [
        b for part in ("src", "app", "test", "wasm/src", "effectful-readline")
        for path in sorted((ROOT / "cli" / part).rglob("*.hs"))
        if ".stack-work" not in path.parts for b in blocks_of(path)]
    exports = {(b.path, w) for b in all_blocks if b.is_import and "module" in b.words
               for w in b.words}
    blocks = [b for b in all_blocks if not b.is_import]
    first_test, defining = {}, collections.defaultdict(list)
    for b in blocks:
        if b.is_test:
            first_test.setdefault(b.path, b.line)
        for name in {*b.names, *b.parts}:
            defining[name].append(b)
        for name in b.parts:
            # makeEffect makes getNode from the constructor GetNode.
            defining[name[0].lower() + name[1:]].append(b)
    instances = [b for b in blocks if b.needs is not None]

    def uses(block, seen):
        if block:
            # A name's signature and equations. Not the other names of a signature.
            same = [b for n in block.names for b in defining[n]
                    if b.path == block.path and len(block.names) == 1]
            return same + [b for w in block.words for b in defining.get(w, ())]
        return [
            i for i in instances
            if all(any(b in seen for b in defining[n])
                   for n in i.needs if n[0].isupper() and n in defining)
        ]

    def of_tests(b):
        # What stands below the first test of a module, and that it doesn't
        # export by name, helps its tests.
        return (b.is_test or b.path.startswith("cli/test/") or b.path.endswith("Spec.hs")
                or b.line >= first_test.get(b.path, b.line + 1)
                and not any((b.path, n) in exports for n in b.names))

    starts = [b for b in blocks if b.path.startswith(("cli/app/", "cli/wasm/"))
              or not b.names and b.needs is None and not of_tests(b)]
    tests = [b for b in blocks if b.is_test or b.path == "cli/test/Main.hs"]
    used, used_by_tests = follow(starts, uses), follow(starts + tests, uses)
    for b in blocks:
        if (len(b.names) == 1 and b not in used
                and (b not in used_by_tests or not of_tests(b))):
            yield Found(b.path, b.line, b.names[0], b in used_by_tests)


# ---- Swift

# From indexstore.h, which Xcode doesn't include: it is in swiftlang/llvm-project.
RECORD = 2
DECLARATION, DEFINITION, REFERENCE = 1, 2, 4
CHILD, BASE, OVERRIDE, CALLED_BY, EXTENDED_BY, ACCESSOR, CONTAINED_BY = (
    1 << n for n in (9, 10, 11, 13, 14, 15, 16))
# The system or the compiler finds types with these by itself.
FOUND_BY_SYSTEM = {"App", "AppIntent", "AppIntentsPackage", "AppShortcutsProvider",
                   "CodingKey", "PreviewProvider", "PreviewRegistry"}
EXTENSION, PARAMETER = 9, 25  # kinds of symbols that have the name of another
DECLARED = r"\b(?:func|var|let|struct|class|enum|actor|protocol|typealias)\s+`?"


class String(ctypes.Structure):
    _fields_ = [("data", ctypes.c_void_p), ("length", ctypes.c_size_t)]

    def __str__(self):
        return ctypes.string_at(self.data, self.length).decode() if self.length else ""


class Index:
    """The functions of libIndexStore, which is a part of Xcode, that this needs."""

    def __init__(self):
        developer = subprocess.run(
            ["xcode-select", "-p"], capture_output=True, text=True, check=True)
        library = ctypes.CDLL(
            developer.stdout.strip()
            + "/Toolchains/XcodeDefault.xctoolchain/usr/lib/libIndexStore.dylib")
        pointer, number = ctypes.c_void_p, ctypes.c_uint64
        self.on_string = ctypes.CFUNCTYPE(ctypes.c_bool, pointer, String)
        self.on_pointer = ctypes.CFUNCTYPE(ctypes.c_bool, pointer, pointer)
        for name, result, *arguments in (
            ("store_create", pointer, ctypes.c_char_p, pointer),
            ("store_units_apply_f", ctypes.c_bool,
             pointer, ctypes.c_uint, pointer, self.on_string),
            ("store_dispose", None, pointer),
            ("unit_reader_create", pointer, pointer, ctypes.c_char_p, pointer),
            ("unit_reader_get_main_file", String, pointer),
            ("unit_reader_get_modification_time", None, pointer,
             ctypes.POINTER(ctypes.c_int64), ctypes.POINTER(ctypes.c_int64)),
            ("unit_reader_dependencies_apply_f", ctypes.c_bool,
             pointer, pointer, self.on_pointer),
            ("unit_reader_dispose", None, pointer),
            ("unit_dependency_get_kind", ctypes.c_int, pointer),
            ("unit_dependency_get_name", String, pointer),
            ("unit_dependency_get_filepath", String, pointer),
            ("record_reader_create", pointer, pointer, ctypes.c_char_p, pointer),
            ("record_reader_occurrences_apply_f", ctypes.c_bool,
             pointer, pointer, self.on_pointer),
            ("record_reader_dispose", None, pointer),
            ("occurrence_get_symbol", pointer, pointer),
            ("occurrence_get_roles", number, pointer),
            ("occurrence_get_line_col", None, pointer,
             ctypes.POINTER(ctypes.c_uint), ctypes.POINTER(ctypes.c_uint)),
            ("occurrence_relations_apply_f", ctypes.c_bool, pointer, pointer, self.on_pointer),
            ("symbol_relation_get_roles", number, pointer),
            ("symbol_relation_get_symbol", pointer, pointer),
            ("symbol_get_usr", String, pointer),
            ("symbol_get_name", String, pointer),
            ("symbol_get_kind", ctypes.c_int, pointer),
        ):
            function = getattr(library, "indexstore_" + name)
            function.restype, function.argtypes = result, arguments
            setattr(self, name, function)

    def units(self, store):
        """Of each of our files that the store knows: its path, when it was
        indexed, and the names of its records"""
        names = []
        self.store_units_apply_f(
            store, 0, None, self.on_string(lambda _, s: (names.append(str(s)), True)[1]))
        for name in names:
            unit = self.unit_reader_create(store, name.encode(), None)
            if not unit:
                continue
            path, records = str(self.unit_reader_get_main_file(unit)), []

            def add(_, d):
                if (self.unit_dependency_get_kind(d) == RECORD
                        and str(self.unit_dependency_get_filepath(d)) == path):
                    records.append(str(self.unit_dependency_get_name(d)))
                return True

            if path.startswith(f"{ROOT}/Nodal/") and os.path.exists(path):
                self.unit_reader_dependencies_apply_f(unit, None, self.on_pointer(add))
                seconds, nanoseconds = ctypes.c_int64(), ctypes.c_int64()
                self.unit_reader_get_modification_time(
                    unit, ctypes.byref(seconds), ctypes.byref(nanoseconds))
                yield os.path.relpath(path, ROOT), seconds.value, records
            self.unit_reader_dispose(unit)

    def occurrences(self, store, record, names, not_reported):
        """Each place with a name: its line, the symbol, its roles, and the
        roles of other symbols in it. The names of symbols go into names."""
        reader = self.record_reader_create(store, record.encode(), None)
        known, found, relations = {}, [], []
        line, column = ctypes.c_uint(), ctypes.c_uint()

        def symbol(s):
            if s not in known:
                known[s] = str(self.symbol_get_usr(s))
                if self.symbol_get_kind(s) in (EXTENSION, PARAMETER):
                    not_reported.add(known[s])
                names[known[s]] = str(self.symbol_get_name(s))
            return known[s]

        @self.on_pointer
        def relate(_, r):
            relations.append((self.symbol_relation_get_roles(r),
                              symbol(self.symbol_relation_get_symbol(r))))
            return True

        @self.on_pointer
        def add(_, o):
            relations.clear()
            self.occurrence_relations_apply_f(o, None, relate)
            self.occurrence_get_line_col(o, ctypes.byref(line), ctypes.byref(column))
            found.append((line.value, symbol(self.occurrence_get_symbol(o)),
                          self.occurrence_get_roles(o), tuple(relations)))
            return True

        self.record_reader_occurrences_apply_f(reader, None, add)
        self.record_reader_dispose(reader)
        return found


def swift(stores):
    index, names = Index(), {}
    places = {}  # of each symbol that is declared
    uses_of = collections.defaultdict(set)
    parent, overrides, bases = {}, collections.defaultdict(set), collections.defaultdict(set)
    extended = {}  # the type of each extension
    starts, tests, indexed, not_reported = set(), set(), set(), set()
    in_tests = lambda path: "Tests/" in path

    for each in stores:
        store = index.store_create(os.fsencode(each), None)
        if not store:
            sys.exit(f"unused.py: there is no index in {each}")
        for path, time, records in index.units(store):
            if time < int(os.path.getmtime(ROOT / path)):
                continue
            indexed.add(path)
            for line, symbol, roles, relations in (
                    o for r in records
                    for o in index.occurrences(store, r, names, not_reported)):
                if roles & DEFINITION:
                    places.setdefault(symbol, (path, line))
                    if names[symbol] == "deinit":
                        overrides[symbol].add("called by the system")
                if roles & (DEFINITION | DECLARATION):
                    for role, other in relations:
                        if role & (CHILD | ACCESSOR):
                            parent[symbol] = other
                        if role & ACCESSOR:
                            uses_of[other].add(symbol)
                        if role & OVERRIDE:
                            overrides[symbol].add(other)
                if roles & REFERENCE:
                    users = [o for role, o in relations
                             if role & (CONTAINED_BY | CALLED_BY | BASE)]
                    for role, other in relations:
                        if role & BASE:
                            bases[other].add(names[symbol])
                        if role & EXTENDED_BY:
                            extended[other] = symbol
                    for user in users:
                        uses_of[user].add(symbol)
                    if not relations:
                        (tests if in_tests(path) else starts).add(symbol)
        index.store_dispose(store)

    parent = {s: extended.get(p, p) for s, p in parent.items()}
    # Behind a property with a wrapper or @State are others, $name and _name.
    named = {(parent.get(s), names[s]): s for s in places}
    for (whole, name), symbol in named.items():
        if name.startswith(("$", "_")) and (property := named.get((whole, name[1:]))):
            uses_of[symbol].add(property)
    sources = {str(p.relative_to(ROOT)): p for d in ("GraphKit/Sources", "Nodal")
               for p in (ROOT / "Nodal" / d).rglob("*.swift")}
    if missing := sorted(set(sources) - indexed):
        sys.exit("unused.py: the index lacks what these files say now, so build "
                 "GraphKit with its tests, and the app: " + ", ".join(missing[:3])
                 + (f" and {len(missing) - 3} more" if missing[3:] else ""))

    def uses(symbol, seen):
        if symbol:
            return [*uses_of[symbol], *([parent[symbol]] if symbol in parent else [])]
        # Who calls a protocol's requirement, or the system, calls what fulfils it.
        return [
            s for s, others in overrides.items()
            if s in places and any(o in seen or o not in places for o in others)
            and (parent.get(s) not in places or parent[s] in seen)
        ]

    starts |= {s for s, b in bases.items() if b & FOUND_BY_SYSTEM}
    tests |= {s for s, (path, _) in places.items() if in_tests(path)}
    used, used_by_tests = follow(starts, uses), follow(starts | tests, uses)
    lines = {path: p.read_text().split("\n") for path, p in sources.items()}
    for symbol, (path, line) in places.items():
        by_tests = symbol in used_by_tests
        if path not in sources or symbol in used or symbol in not_reported:
            continue
        # A type that is found stands for its members.
        whole = parent.get(symbol)
        if whole in places and whole not in (used if by_tests else used_by_tests):
            continue
        # Not what the compiler or a macro adds. And not cases of enums, which
        # can come from their raw values.
        name = names[symbol]
        declared = DECLARED + re.escape(name.split("(")[0]) + r"(?!\w)"
        if re.search(declared, lines[path][line - 1]):
            yield Found(path, line, name, by_tests)


# ---- the exceptions


def exceptions():
    """The pairs of a path and a name, both with * as in a shell"""
    pairs, reason = [], False
    for number, line in enumerate(EXCEPTIONS.read_text().split("\n"), 1):
        if not line.strip():
            reason = False
        elif line.startswith("#"):
            reason = True
        else:
            path, _, names = line.partition(": ")
            if not reason or not names.strip():
                sys.exit(f"{EXCEPTIONS}:{number}: error: this needs '# a reason' above it, "
                         "and the form 'path: name name'")
            pairs += [(path, name) for name in names.split()]
    return pairs


def main(language="", *stores):
    if language == "haskell" and not stores:
        found, ours = haskell(), "cli/"
    elif language == "swift" and stores:
        found, ours = swift(stores), "Nodal/"
    else:
        sys.exit(__doc__)
    allowed = [pair for pair in exceptions() if pair[0].startswith(ours)]
    needed, new = set(), []
    first = {(f.path, f.name): f for f in sorted(found, reverse=True)}
    for f in sorted(first.values()):
        matching = [(path, name) for path, name in allowed
                    if fnmatch.fnmatchcase(f.path, path) and fnmatch.fnmatchcase(f.name, name)]
        needed.update(matching)
        if not matching:
            new.append(f)
    for path, name in allowed:
        if (path, name) not in needed:
            print(f"scripts/unused.txt: no longer needed: {path}: {name}")
    for f in new:
        print(f"{f.path}:{f.line}: error: "
              + (f"only tests use {f.name}" if f.by_tests else f"nothing uses {f.name}"))
    if new:
        print(f"{len(new)} new. Remove them, or give the reason in scripts/unused.txt")
        sys.exit(1)


if __name__ == "__main__":
    try:
        main(*sys.argv[1:])
    except SystemExit as e:
        if isinstance(e.code, str):
            print(e.code, file=sys.stderr)
            sys.exit(2)
        raise
    except Exception:  # Python would exit with 1, as if it had found something.
        traceback.print_exc()
        sys.exit(2)
