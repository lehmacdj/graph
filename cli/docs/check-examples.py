#!/usr/bin/env python3
"""Run the `ge` examples of the documents and compare what it prints.

usage: check-examples.py [--bin PATH] [--fill] FILE.md ...
       check-examples.py [--bin PATH] --run 'GRAPH' 'cmd' ...

Without --bin it runs the `ge` that `stack build` installed last in
cli/.stack-work. commands.md and path-language.md have the examples.

Each ```ge fenced block in a document is an example:

    ```ge
    graph: 0 -a-> 1, 0 -b-> 2, 1 -c-> 9, 2 -c-> 9
    $ ls (a & b)/@/c
    no targets
    $ ge -e 'cd zz'
    ...
    [exit code 1]
    ```

The graph line lists edges (`0 -a-> 1`, label quoted if needed) and
bare nodes (`3`), comma separated; node 0 is the current node and the
nodes are the zero-padded NIDs @000000000000, ...; `@N` in a command is
expanded to that. Each `$` command runs on a fresh copy of the graph
(write `cmd; cmd` for a sequence). A `$ cmd` line is fed to the REPL
(`cmd ↵ cmd` as two lines of one session); a
`$ ge -e 'cmd'` or `$ ge --dry-run -e 'cmd'` line is run as that one-shot
invocation (the graph directory is supplied). The lines after it are what
`ge` printed, cleaned: colour codes removed, those NIDs shortened to
`@N`, the timestamp column of `ls` dropped, stdout then stderr, long
lines wrapped with a four-space continuation indent, the scratch
directory of the graph shown as `GRAPH`. Then `[exit code N]` when ge
did not exit with 0, and `+ 0 -a-> 1` and `- 0 -a-> 1` lines for the
edges the command created or deleted in the node files.

--fill rewrites the outputs in place. Without it the script reports every
example whose output differs, and exits with 1 if any does. The comparison
ignores line breaks and runs of spaces, so wrapping does not matter.
--run prints what commands do on a graph written like that.

`ge` coordinates its file access through a system service, so it does not
run in a sandbox that hides that. Graphs and `ge`'s own data are written to
a temporary directory, which is removed at the end.
"""
import concurrent.futures
import glob
import json
import os
import re
import shutil
import subprocess
import sys
import tempfile
import textwrap

CLI = os.path.dirname(os.path.dirname(os.path.abspath(__file__)))
BIN = None
ENV = dict(os.environ, EDITOR="true")
GRAPHS = None  # the temporary directory, set by main


def default_bin():
    found = glob.glob(CLI + "/.stack-work/install/*/*/*/bin/ge")
    if not found:
        sys.exit("no ge in cli/.stack-work: build it, or give --bin")
    return max(found, key=os.path.getmtime)


def nid(n):
    return "@" + str(n).zfill(12)


def expand(s):
    return re.sub(r"@(\d{1,11})\b", lambda m: nid(m.group(1)), s)


def short(t):
    t = re.sub(r"\x1b\[[0-9;]*m", "", t)
    t = re.sub(r"@0{6,}(\d{1,6})\b", r"@\1", t)
    # file names of small nodes, as damage messages and dry runs print them
    return re.sub(r"\b0{6,}(\d{1,6})\.json\b", r"\1.json", t)


def edges_of(d):
    es = set()

    def sh(n):
        return re.sub(r"^0{6,}(\d+)$", r"\1", n)

    for f in glob.glob(d + "/*.json"):
        try:
            j = json.load(open(f))
        except Exception:
            continue
        for e in j.get("outgoing", []):
            if re.match(r"^[0-9:.\-]+$", e["t"]) or e["t"] in ("origin",):
                continue
            label = e["t"] if re.match(r"^[A-Za-z0-9_-]+$", e["t"]) else json.dumps(e["t"])
            es.add(f"{sh(j['id'])} -{label}-> {sh(e['n'])}")
    return es


FLAGS = ["--test-only-nid-generation-seed", "0",
         "--test-only-monotonic-increasing-deterministic-time"]


def ge(dirarg, inp, new, extra=(), timeout=120):
    """Exit code, stdout and stderr of a run of `ge`."""
    args = [BIN] + FLAGS + (["--new"] if new else []) + [dirarg] + list(extra)
    try:
        p = subprocess.run(args, input=inp, capture_output=True, text=True,
                           timeout=timeout, env=ENV)
        return p.returncode, p.stdout, p.stderr
    except subprocess.TimeoutExpired:
        return -1, "", f"TIMEOUT {timeout}s"


def on_fresh(directory, make, *args):
    """Run `ge` on the directory that make() creates. On a loaded machine
    some runs are killed from outside (exit code -9), whatever they do: such
    a run is made again, on a directory made again."""
    for _ in range(4):
        shutil.rmtree(directory, ignore_errors=True)
        make()
        result = ge(directory, *args)
        if result[0] != -9:
            break
    return result


def write_graph(directory, graph):
    """Write the example's graph into the node files of a new graph
    directory, as the golden tests write their base graphs: `mk` creates no
    node with a written id, so the graph cannot be made with `mk @a/l/@b`.
    Each edge is recorded in the file of both its nodes."""
    nodes = {}

    def node(n):
        key = str(n).zfill(12)
        if key not in nodes:
            path = os.path.join(directory, key + ".json")
            if os.path.exists(path):
                nodes[key] = json.load(open(path))
            else:
                nodes[key] = {"id": key, "incoming": [], "outgoing": []}
        return nodes[key]

    for tok in [t.strip() for t in graph.split(",") if t.strip()]:
        m = re.match(r'^(\d+)\s+-("[^"]*"|[^\s>]+)->\s+(\d+)$', tok)
        if m:
            a, l, b = m.groups()
            label = json.loads(l) if l.startswith('"') else l
            out = {"t": label, "n": node(b)["id"]}
            inc = {"t": label, "n": node(a)["id"]}
            if out not in node(a)["outgoing"]:
                node(a)["outgoing"].append(out)
            if inc not in node(b)["incoming"]:
                node(b)["incoming"].append(inc)
        elif re.match(r"^\d+$", tok):
            node(tok)
        else:
            sys.exit(f"bad graph item: {tok!r}")
    for key, value in nodes.items():
        with open(os.path.join(directory, key + ".json"), "w") as f:
            json.dump(value, f, separators=(",", ":"))


def clean_stdout(so):
    out = []
    for line in short(so).split("\n"):
        line = line.replace("g> ", "")
        if line.strip() in ("", "Goodbye!"):
            continue
        # the ls timestamp column, deterministic in these runs
        line = re.sub(r"\s+now$", "", line)
        out.append(line.rstrip())
    return out


ONESHOT = re.compile(r"^ge\s+((?:--dry-run\s+)?)-e\s+'(.*)'\s*$")


def run_example(graph, cmds):
    """Run each command on a fresh copy of the graph; return the output
    lines of each."""
    base = tempfile.mkdtemp(prefix="ge-", dir=GRAPHS)
    os.rmdir(base)
    # a new graph with the program's own nodes, then the example's graph
    rc, so, se = on_fresh(base, lambda: None, "\n", True)
    if rc != 0 or se.strip():
        raise RuntimeError(f"no new graph (exit code {rc}): {se.strip()}")
    write_graph(base, graph)
    before = edges_of(base)
    results = []
    for c in cmds:
        w = base + "-w"
        copy = lambda: shutil.copytree(base, w)
        m = ONESHOT.match(c)
        if m:
            extra = (["--dry-run"] if m.group(1) else []) + ["-e", expand(m.group(2))]
            rc, so, se = on_fresh(w, copy, None, False, extra)
        else:
            # ` ↵ ` separates the lines of one REPL session
            rc, so, se = on_fresh(w, copy, expand(c).replace(" ↵ ", "\n") + "\n", False)
        after = edges_of(w)
        shutil.rmtree(w)
        so = so.replace(w + "/", "GRAPH/").replace(w, "GRAPH")
        se = se.replace(w + "/", "GRAPH/").replace(w, "GRAPH")
        lines = clean_stdout(so)
        lines += [l.rstrip() for l in short(se).rstrip("\n").split("\n") if l.strip()]
        if rc != 0:
            lines += [f"[exit code {rc}]"]
        lines += ["+ " + e for e in sorted(after - before)]
        lines += ["- " + e for e in sorted(before - after)]
        results.append(lines)
    shutil.rmtree(base, ignore_errors=True)
    return results


def wrap(lines, width=78):
    out = []
    for line in lines:
        if len(line) <= width:
            out.append(line)
            continue
        parts = textwrap.wrap(line, width=width, initial_indent="",
                              subsequent_indent="    ",
                              break_long_words=False, break_on_hyphens=False)
        out.extend(parts)
    return out


def canon(lines):
    """One string for comparison, with the wrapping undone."""
    return " ".join(" ".join(lines).split())


BLOCK = re.compile(r"^( *)```ge\n(.*?)^\1```\n", re.S | re.M)


def parse_block(body, indent=""):
    lines = body.rstrip("\n").split("\n")
    lines = [l[len(indent):] if l.startswith(indent) else l.lstrip()
             for l in lines]
    graph = ""
    i = 0
    if lines and lines[0].startswith("graph:"):
        graph = lines[0][len("graph:"):].strip()
        i = 1
    cmds = []
    outs = []
    for line in lines[i:]:
        if line.startswith("$ "):
            cmds.append(line[2:])
            outs.append([])
        elif cmds:
            outs[-1].append(line)
        else:
            sys.exit(f"unexpected line before a command: {line!r}")
    return graph, cmds, outs


def render_block(graph, cmds, outs, indent=""):
    lines = []
    if graph:
        lines.append("graph: " + graph)
    for c, o in zip(cmds, outs):
        lines.append("$ " + c)
        lines.extend(wrap(o, width=78 - len(indent)))
    return "".join(indent + l + "\n" for l in ["```ge"] + lines + ["```"])


def process(path, fill):
    text = open(path).read()
    blocks = [(m.group(1),) + parse_block(m.group(2), m.group(1))
              for m in BLOCK.finditer(text)]
    with concurrent.futures.ThreadPoolExecutor(max_workers=6) as pool:
        gots = list(pool.map(lambda b: run_example(b[1], b[2]), blocks))
    failures = []
    count = 0
    it = iter(zip(blocks, gots))

    def replace(m):
        nonlocal count
        (indent, graph, cmds, outs), got = next(it)
        for c, want, have in zip(cmds, outs, got):
            count += 1
            if canon(want) != canon(have):
                failures.append((graph, c, want, have))
        return render_block(graph, cmds, got, indent) if fill else m.group(0)

    new = BLOCK.sub(replace, text)
    if fill and new != text:
        open(path, "w").write(new)
    return count, failures


def main():
    global BIN, GRAPHS
    a = sys.argv[1:]
    if a[:1] == ["--bin"]:
        BIN = os.path.abspath(a[1])
        a = a[2:]
    if not a:
        sys.exit(__doc__)
    BIN = BIN or default_bin()
    with tempfile.TemporaryDirectory(prefix="ge-examples-") as scratch:
        GRAPHS = scratch
        ENV["XDG_DATA_HOME"] = scratch + "/xdg"
        sys.exit(run(a))


def run(a):
    if a[0] == "--run":
        for c, lines in zip(a[2:], run_example(a[1], a[2:])):
            print("$ " + c)
            print("\n".join(wrap(lines)))
        return 0
    fill = a[0] == "--fill"
    bad = 0
    for path in a[1:] if fill else a:
        count, failures = process(path, fill)
        print(f"{path}: {count} examples, {len(failures)} differ")
        bad += len(failures)
        for graph, c, want, have in failures:
            print(f"  graph: {graph}\n  $ {c}")
            print("  documented:")
            for l in want:
                print("    " + l)
            print("  build:")
            for l in have:
                print("    " + l)
    return 1 if bad else 0


if __name__ == "__main__":
    main()
