"""Runs what the programs' own code does, for compare.py."""

import json
import os
import pathlib
import subprocess
import tempfile

HERE = pathlib.Path(__file__).resolve().parent
CLI = HERE.parent.parent / "cli"
BUILD = pathlib.Path(os.environ.get(
    "STORES_BUILD", pathlib.Path(tempfile.gettempdir()) / "graph-stores"))
HASKELL = BUILD / "haskell/driver"


def build():
    """Needs the CLI's library built (stack build)."""
    HASKELL.parent.mkdir(parents=True, exist_ok=True)
    subprocess.run(["swift", "build", "--scratch-path", BUILD / "swift"],
                   cwd=HERE, check=True)
    subprocess.run(
        ["stack", "exec", "--", "ghc", "-O0", "-package", "graph",
         "-outputdir", HASKELL.parent, "-o", HASKELL,
         HERE / "haskell/Driver.hs"], cwd=CLI, check=True)


def ge_path():
    return os.environ.get("GE") or subprocess.run(
        ["stack", "exec", "which", "ge"], cwd=CLI, check=True, text=True,
        capture_output=True).stdout.strip()


class Refused(Exception):
    pass


class Swift:
    """Stores of GraphLogStore, which answer one command after another"""

    def __init__(self):
        binary = next(BUILD.glob("swift/**/Debug/StoreDriver"), None) or \
            next(BUILD.glob("swift/debug/StoreDriver"))
        self.process = subprocess.Popen(
            [binary], stdin=subprocess.PIPE, stdout=subprocess.PIPE,
            text=True)

    def __call__(self, id=None, **command):
        if id is not None:
            command["id"] = str(id)
        self.process.stdin.write(json.dumps(command) + "\n")
        self.process.stdin.flush()
        answer = self.process.stdout.readline().strip()
        if not answer:
            raise EOFError("the Swift driver ended")
        if answer.startswith("error"):
            raise Refused(answer)
        return answer

    def verdicts(self, operations):
        """What each is, and its id"""
        return self(verdicts=[o.hex() for o in operations]).split()

    def close(self):
        self.process.stdin.close()
        self.process.wait()


def haskell_verdicts(operations):
    return subprocess.run(
        [HASKELL, "verdicts"], check=True, text=True, capture_output=True,
        input="".join(o.hex() + "\n" for o in operations)).stdout.split()


def haskell_replay(database):
    subprocess.run([HASKELL, "replay", database], check=True)


def ge(program, directory, command, creating=False):
    """Returns whether it succeeded, and what it printed."""
    done = subprocess.run(
        [program, *(["--new", "--sqlite"] if creating else []), directory,
         "-e", command], text=True, stdin=subprocess.DEVNULL,
        stdout=subprocess.PIPE, stderr=subprocess.STDOUT,
        env={**os.environ, "XDG_DATA_HOME": str(
            pathlib.Path(directory).parent / "xdg")})
    # That nothing syncs these graphs is said each time
    return done.returncode == 0, "".join(
        x for x in done.stdout.splitlines(True)
        if "(sync-service-not-running)" not in x)
