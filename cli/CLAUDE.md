# CLI Project Documentation

This directory contains the Haskell CLI implementation for the graph project.

Use the `language-design` skill when designing or changing the semantics of the Command or Path languages.

## Key Documentation

- **[MyPrelude Usage](docs/MyPrelude.md)** - Custom prelude built on ClassyPrelude with additional utilities. Read this first to understand import rules, collections, effects, and common patterns.

- **[The path language](docs/path-language.md)** - The surface language: syntax, what each operator means, the product rule and joins, unions, refused and warned paths, and the laws. **[Commands and paths](docs/commands.md)** - What each command does with a path, including `mk`, the settings, and what happens when a command fails. After changing either, or what `ge` prints, run `docs/check-examples.py docs/commands.md docs/path-language.md` (outside a sandbox): it runs their examples on the installed build and reports the ones whose output differs.
- **[Route patterns](docs/path-route-ir.md)** - For changing the compiler or `mk`: what spans the modules, why queries have no limit, and what the tests of the laws leave out. The modules' headers say how each part works.

- **[Damaged graphs](docs/damaged-graphs.md)** - What counts as damage to a graph's node files, how commands refuse to edit and warn when reading next to it, what `fsck` reports and what `fix` repairs.

- **[SQLite graphs](docs/sqlite-graphs.md)** - Graphs stored in a SQLite database (a log of operations and its tables) and a blob store instead of node files: creating them, how commands differ on them, the modules that implement them, and their tests.

- **[WebAssembly](docs/wasm.md)** - Reference for the wasm module (path parsing, syntax feedback, completion) for the browser extension: its JavaScript and Haskell APIs, how to build and test it, and what code it compiles must not reach.

- **[Testing Best Practices](docs/Testing.md)** - Guidelines for writing tests, including in-file tests, test utilities, golden tests, and avoiding cyclic imports.

