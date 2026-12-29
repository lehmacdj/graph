import GraphStore

/// How a rebuild leaves the graph that it can't finish, and how the edits in it can be kept.
public struct RebuildRefusal: Equatable, Sendable, CustomStringConvertible {
    let directory: String
    /// Whether the tables are empty or incomplete already.
    let isUnfinished: Bool
    /// Whether nothing but another copy of the graph helps, as opposed to an update of the
    /// program, say, or free space.
    let isDamage: Bool
    /// Whether the changes seem to be there, so that the damage is in what is beside them.
    let hasLog: Bool
    /// Nil if it can't be read.
    let mode: LogStore.Mode?
    /// How many changes aren't uploaded. Nil if that isn't certain.
    let unsent: Int?

    public var description: String {
        let state = isUnfinished
            ? "This graph is only partly rebuilt from its log. It can be read, but is incomplete, "
                + "and can't be changed until a rebuild succeeds. That failed now"
            : "The graph wasn't rebuilt, and is as it was before"
        let keep = "\(state). Keep the directory \(directory)"
        if !isDamage { return keep }
        return keep + (hasLog ? ": the newest edits are most likely still in it. " : ". ") + help
    }

    private var help: String {
        let backup = "Nothing repairs the damage in place, and a backup lacks what was edited since "
            + "it was made"
        let join = "this device can receive the graph again with ge sync join, once that directory "
            + "is moved away as a whole. Keep it there too"
        let lacks = ", since a new join lacks what isn't uploaded"
        func command(_ name: String) -> String { shellCommand(name, shellQuoted(directory)) }
        switch mode {
        case .local?: return backup
        case nil: return "\(backup). If the graph is synced, \(join)\(lacks)"
        // The engine finishes a rebuild before anything else, so it sends nothing.
        case .synced? where isUnfinished:
            if unsent == 0 { return "Every change is uploaded, so \(join)" }
            let edits = switch unsent {
            case 1?: "1 change isn't uploaded"
            case let count?: "\(count) changes aren't uploaded"
            case nil: "Changes may not be uploaded"
            }
            return "\(edits), and no command can send \(unsent == 1 ? "it" : "them") from there "
                + "now. The rest is in the bucket: \(join)\(lacks)"
        case .synced?:
            return "\(command("ge sync repair")) sends what only this device has, as far as it finds "
                + "it and can read it, while the sync service runs. If the graph isn't set up to "
                + "sync on this device, \(command("ge sync add")) comes first, and if this device "
                + "is retired, \(command("ge sync rejoin")). After that, \(join)\(lacks)"
        }
    }
}
