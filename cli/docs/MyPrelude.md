# MyPrelude

Every module imports `MyPrelude`, which is ClassyPrelude with more in it; its export list says what. Only the `MyPrelude.*` modules, and `Utils.Testing.External` for them, import `ClassyPrelude`, and none imports `Prelude` for what these have.

- **Collections**: prefer `Set` and `Map`. The ordered ones (`OSet`, `OMap`) are for where the order means something, or where the code around already has them. All of `mono-traversable` is there without a prefix, and is the way to fold and convert collections (`mapToList`, `setFromList`).
- **Lenses**: when an operator is missing, add that one to the exports of `MyPrelude/Collections.hs`. Exporting them all would take names that other code uses.
- **Effects**: import `State` and `Reader` in the module that uses them, from `Effectful.State.Dynamic` and `Effectful.Reader.Dynamic`. With dynamic dispatch an interpreter can keep them in an `IORef`. `Members '[A, B] es` is for several effects, `A :> es` for one. `Input` (`Effect.Input`) and `fromException` (`Error.Interrupt`) are not in `MyPrelude`; their modules say why.
- **Traces**: `trace` and its siblings are a good way to check what happens at runtime, and are never committed: each has a warning, and CI fails on warnings. A trace prints only when its value is used, so put it on an argument that is evaluated. The `traceMarker*` ones write to the event log, not to the terminal.
