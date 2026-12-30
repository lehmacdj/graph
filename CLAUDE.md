This repository contains multiple implementations of a graph data structure for organizing data in a more expressive way than traditional filesystem trees.

## Builds and tests

- Several agents often work on one machine. Put `scripts/slot.py build` before whole builds, and `scripts/slot.py suite` before whole test suites and timings. It waits for a free place, first come, first served. Tests of a few modules run without it. Its help says the rest. It needs to run outside of a sandbox.
- `scripts/slot.py first` is one extra place, only for what the user or the agent that coordinates the work calls most urgent.
- On a Mac, run whole suites on a disk in memory too, for example `scripts/slot.py suite scripts/on-ram-disk.sh swift test`. Otherwise they slow each other down.
- Land commits on the local `main` with `scripts/merge.sh <revset>`, on a Mac. It tests them on top of `main` with the suites that their files call for, and moves `main` only if all pass; it never pushes.
