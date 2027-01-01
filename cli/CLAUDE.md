# The CLI, in Haskell

Use the `language-design` skill when designing or changing the semantics of the Command or Path languages.

- [MyPrelude](docs/MyPrelude.md): imports, collections and effects. Read it before you write Haskell here.
- [The path language](docs/path-language.md): syntax, meaning and laws. [Commands](docs/commands.md): what each command does with a path. After changing either, or what `ge` prints, run `docs/check-examples.py docs/commands.md docs/path-language.md` outside a sandbox.
- [Route patterns](docs/path-route-ir.md): for changing the compiler or `mk`.
- [Damaged graphs](docs/damaged-graphs.md): damage to node files, `fsck` and `fix`.
- [SQLite graphs](docs/sqlite-graphs.md): how they differ, and the modules and tests.
- [WebAssembly](docs/wasm.md): the module for the browser extension, and what its code must not reach.
- [Testing](docs/Testing.md): how to write and run tests.
