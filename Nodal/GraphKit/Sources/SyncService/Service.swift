import Foundation

/// The sync service `graph-syncd`, a stub: the prototype of syncing was
/// removed, and the engine that replaces it (docs/storage-sync-next.md) isn't
/// built. The rest of this module (arguments, configuration, credentials,
/// launch agent) waits for that engine; nothing runs it now.
public enum GraphSyncd {
    /// Runs the service with `argv` and returns its exit status. `run`, which
    /// launchd starts, succeeds, so that launchd doesn't start it again.
    public static func main(_ argv: [String]) -> Int32 {
        let name = Invocation.programName(argv0: argv.first)
        FileHandle.standardError.write(Data("\(name): \(notAvailable)\n".utf8))
        return argv.dropFirst().first == "run" ? 0 : 1
    }

    public static let notAvailable =
        "this version can't sync graphs: the first design of syncing was removed, and its "
        + "replacement isn't finished (sync-not-available)"
}
