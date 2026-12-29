#!/usr/bin/env python3
"""Time commands of ge on a generated graph, for one ge or to compare two.

usage: bench-ge.py <ge> [<other ge>] [--items N] [--rounds N] [--limit SECONDS]
         [--only TEXT]

Run it by hand, before and after a change that should make ge faster or that
could make it slower. It isn't a test: what it prints depends on the machine.

--items (default 5000) sets the size of the graph: a little more nodes than that,
and about 5 times as many edges. --rounds (default 5) is how often each command runs
after a first run that doesn't count, --limit (default 60) when a run is
stopped, and --only leaves out commands without the text.

Two programs run by turns, and what they print must be the same: "differs"
marks a command where it isn't. Processor time (cpu) depends less on what else
the machine does than the time that passes (wall), but it isn't free of it:
repeat a comparison that matters. Times are medians, and memory (MB) is the most
of any run. A build without optimization, which is what stack.yaml makes, isn't
comparable with an optimized one.

The graph is always the same for a size. Each run gets a clone of it, and all of
it is in a temporary directory, which goes away at the end.
"""

import argparse
import hashlib
import json
import os
import random
import shutil
import statistics
import subprocess
import sys
import tempfile
import threading
import time
from pathlib import Path

BASE62 = "0123456789ABCDEFGHIJKLMNOPQRSTUVWXYZabcdefghijklmnopqrstuvwxyz"
ORIGIN = "000000000000"
TAGS = "pbYxBO6fzBQV"

# {files} is a directory with files to import
COMMANDS = [
    # everyday ones
    "nid",
    "ls",
    'at inbox/"item 77" ls',
    'ls inbox/"item 77"/author',
    "ls area-1/*/*",
    "ls #tag-003/. & inbox/*",
    "mk area-1/sub-1/new",
    "mk inbox/new/author/@",
    'mv inbox/"item 77" area-1/sub-1',
    'rm inbox/"item 77"',
    'tag #tag-150 inbox/"item 77"',
    "at area-1/sub-1 text note hello",
    ":import {files}",
    "fsck",
    "gc",
    # at a node with many links, whose labels aren't all looked up
    "cd inbox; nid",
    "at inbox ls",
    'at inbox rn "item 77" other',
    # many nodes in one command: each tag's name is read once
    'at inbox/regex:"^item [1-3][0-9][0-9]$" tag #tag-150 @',
    'rm inbox/regex:"^item [1-3][0-9][0-9]$"',
    # many walks through few nodes, of which only the ends or last edges count
    "rm inbox/*/author/~author",
    "cd inbox/*/status/~status",
]


def generate(directory: Path, items: int) -> None:
    """Node files of a graph like one that a person keeps: notes in areas, an
    inbox, people, statuses, and tags of which few have many members."""
    rng = random.Random(11)
    nodes: dict[str, dict] = {}

    def node(nid: str) -> dict:
        return nodes.setdefault(nid, {"id": nid, "incoming": [], "outgoing": []})

    def edge(source: str, label: str, sink: str) -> None:
        node(source)["outgoing"].append({"t": label, "n": sink})
        node(sink)["incoming"].append({"t": label, "n": source})

    def child(source: str, label: str) -> str:
        nid = "".join(rng.choice(BASE62) for _ in range(12))
        edge(source, label, nid)
        return nid

    def item(source: str, label: str) -> str:
        nid = child(source, label)
        edge(nid, "author", rng.choice(people))
        edge(nid, "status", rng.choice(statuses))
        return nid

    areas = [child(ORIGIN, f"area-{i}") for i in range(40)]
    subs = [child(area, f"sub-{i}") for area in areas for i in range(10)]
    all_people = child(ORIGIN, "people")
    people = [child(all_people, f"person-{i}") for i in range(50)]
    all_statuses = child(ORIGIN, "statuses")
    statuses = [child(all_statuses, s) for s in ("open", "done", "later")]
    inbox = child(ORIGIN, "inbox")
    notes: list[str] = []
    for i in range(items // 2):
        notes.append(item(rng.choice(subs), f"note {i}"))
        for _ in range(rng.randint(0, 3)):
            edge(notes[-1], "ref", rng.choice(notes))
    notes += [item(inbox, f"item {i}") for i in range(max(400, items // 2))]
    for i in range(200):
        tag = child(TAGS, f"tag-{i:03}")
        for nid in rng.sample(notes, max(2, items // 5 // (i + 1))):
            edge(tag, "", nid)

    directory.mkdir()
    for nid, content in nodes.items():
        (directory / f"{nid}.json").write_text(json.dumps(content))
    for i, nid in enumerate(notes[::10]):
        # every fourth is too long to be stored in the database
        text = f"content {i}\n" * (200 if i % 4 == 0 else 1)
        (directory / f"{nid}.data").write_text(text)
    edges = sum(len(content["outgoing"]) for content in nodes.values())
    print(f"{len(nodes)} nodes, {edges} edges")


def clone(source: Path, target: Path) -> None:
    option = "-Rc" if sys.platform == "darwin" else "-R"
    subprocess.run(["cp", option, source, target], check=True)


class Runner:
    def __init__(self, scratch: Path, limit: float):
        self.scratch = scratch
        self.limit = limit
        self.runs = 0
        (scratch / "xdg").mkdir()
        self.env = dict(os.environ, XDG_DATA_HOME=str(scratch / "xdg"))

    def run(self, ge: Path, arguments: list[str]) -> dict:
        """What one run took, and a hash of what it printed. Ids and times that
        ge makes up are the same in each run."""
        start = time.monotonic()
        fixed = [
            "--test-only-nid-generation-seed=0",
            "--test-only-monotonic-increasing-deterministic-time",
        ]
        with tempfile.TemporaryFile(dir=self.scratch) as output:
            process = subprocess.Popen(
                [ge, *fixed, *arguments],
                stdin=subprocess.DEVNULL,
                stdout=output,
                stderr=subprocess.STDOUT,
                env=self.env,
            )
            timer = threading.Timer(self.limit, process.kill)
            timer.start()
            try:
                _, status, usage = os.wait4(process.pid, 0)
            except BaseException:
                process.kill()
                raise
            finally:
                timer.cancel()
            wall = time.monotonic() - start
            process.returncode = os.waitstatus_to_exitcode(status)
            output.seek(0)
            printed = output.read()
        unit = 1 << 20 if sys.platform == "darwin" else 1 << 10
        return {
            "cpu": usage.ru_utime + usage.ru_stime,
            "wall": wall,
            "memory": usage.ru_maxrss // unit,
            "stopped": wall >= self.limit,
            "code": process.returncode,
            "printed": printed,
        }

    def command(self, ge: Path, graph: Path, command: str) -> dict:
        self.runs += 1
        copy = self.scratch / f"run-{self.runs}"
        clone(graph, copy)
        try:
            result = self.run(ge, [str(copy), "-e", command])
        finally:
            shutil.rmtree(copy)
        printed = result["printed"].replace(str(copy).encode(), b"")
        result["printed"] = hashlib.sha256(printed).hexdigest(), result["code"]
        return result


def summary(runs: list[dict]) -> dict:
    result = {k: statistics.median(run[k] for run in runs) for k in ("cpu", "wall")}
    result["memory"] = max(run["memory"] for run in runs)
    result["stopped"] = any(run["stopped"] for run in runs)
    return result


def shown(times: dict) -> str:
    if times["stopped"]:
        return f"{'stopped':>21}"
    return f"{times['cpu']:7.3f}{times['wall']:8.3f}{times['memory']:6}"


def main() -> None:
    parser = argparse.ArgumentParser(
        description=__doc__, formatter_class=argparse.RawDescriptionHelpFormatter
    )
    parser.add_argument("ge", nargs="+", type=Path)
    parser.add_argument("--items", type=int, default=5000)
    parser.add_argument("--rounds", type=int, default=5)
    parser.add_argument("--limit", type=float, default=60)
    parser.add_argument("--only", default="")
    options = parser.parse_args()
    programs = [ge.resolve() for ge in options.ge]
    if len(programs) > 2:
        parser.error("at most two programs")
    if min(options.items, options.rounds) < 1:
        parser.error("--items and --rounds must be at least 1")

    with tempfile.TemporaryDirectory(prefix="bench-ge-") as directory:
        scratch = Path(directory)
        generate(scratch / "node-files", options.items)
        files = scratch / "files"
        files.mkdir()
        for i in range(20):
            (files / f"note{i}.md").write_text(f"# Note {i}\n" + "some text\n" * 200)
        runner = Runner(scratch, options.limit)
        heads = "".join(f"{'cpu':>7}{'wall':>8}{'MB':>6}" for _ in programs)
        print(heads + ("  cpu ratio" if len(programs) == 2 else ""))

        def report(command: str, runs: list[list[dict]]) -> None:
            times = [summary(of_program) for of_program in runs]
            line = "".join(map(shown, times))
            if len(times) == 2:
                if any(t["stopped"] for t in times):
                    line += " " * 11
                else:
                    line += f"{times[0]['cpu'] / times[1]['cpu']:10.2f}x"
                if len({run["printed"] for of_program in runs for run in of_program}) > 1:
                    line += "  differs"
            load = os.getloadavg()[0]
            print(f"{line}  {command}  (load {load:.0f})", flush=True)

        importing = []
        for number, ge in enumerate(programs):
            graph = scratch / f"graph-{number}"
            source = str(scratch / "node-files")
            runner.limit = max(options.limit, 600)
            result = runner.run(
                ge, ["--import-node-files", source, str(graph), "-e", "nid"]
            )
            if result["code"] != 0:
                sys.exit(f"{ge} can't import: {result['printed'].decode()}")
            result["printed"] = ""
            importing.append([result])
        runner.limit = options.limit
        if options.only in "--import-node-files":
            report("--import-node-files", importing)

        # both programs get the graph that the first one made
        graph = scratch / "graph-0"
        for command in COMMANDS:
            if options.only not in command:
                continue
            runs: list[list[dict]] = [[] for _ in programs]
            for turn in range(options.rounds + 1):
                for number, ge in enumerate(programs):
                    line = command.replace("{files}", str(files))
                    result = runner.command(ge, graph, line)
                    if turn > 0 or result["stopped"]:
                        runs[number].append(result)
                if any(run["stopped"] for of_program in runs for run in of_program):
                    break
            for number, of_program in enumerate(runs):
                if not of_program:
                    # the other one was stopped in the first turn
                    runs[number].append(
                        runner.command(programs[number], graph, line)
                    )
            report(command, runs)


main()
