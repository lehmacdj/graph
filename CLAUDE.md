This repository contains multiple implementations of a graph data structure for organizing data in a more expressive way than traditional filesystem trees.

## Builds and tests

- Several agents often work on one machine. Run whole builds as `scripts/slot.py build <command>`, and whole test suites and timings as `scripts/slot.py suite <command>`, outside of a sandbox: it waits for a free place. Tests of a few modules run without it. The place `first` is only for what the user or the agent that coordinates the work calls most urgent.
- On a Mac, run whole suites on a disk in memory too, for example `scripts/slot.py suite scripts/on-ram-disk.sh swift test`. Otherwise they slow each other down.
- Land commits on the local `main` with `scripts/merge.sh <revset>`, on a Mac and outside of a sandbox, instead of `jj tug` or `jj b m`. It tests them on top of `main` with the suites that their files call for, waits for its own places in `slot.py` (don't put it inside one), and moves `main` only if all pass; it never pushes.
