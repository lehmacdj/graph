import GraphStore

/// How a rebuild leaves the graph that it can't finish, and how the edits in it can be kept.
public struct RebuildRefusal: Equatable, Sendable, CustomStringConvertible {
    let directory: String
    /// Whether the tables are empty or incomplete already.
    let isUnfinished: Bool
    /// Whether nothing but another copy of the graph helps, as opposed to an update of the
    /// program, say, or free space.
    let isDamage: Bool
    /// Nil if it can't be read.
    let mode: LogStore.Mode?
    /// How many changes aren't uploaded, counted up to `LogStore.mostUnsentCounted`, if that
    /// can be read.
    let unsent: Int?

    public var description: String {
        let state = isUnfinished
            ? "This graph is only partly rebuilt from its log. It can be read, but is incomplete, "
                + "and can't be changed until a rebuild succeeds. That failed now"
            : "The graph wasn't rebuilt, and is as it was before"
        return isDamage ? "\(state). \(help)" : state
    }

    private var help: String {
        let backup = "Keep the directory \(directory). Nothing repairs a damaged log, so only a "
            + "backup can take its place, which lacks what was edited since it was made"
        let join = "this device can receive the graph again with ge sync join, once the directory "
            + "\(directory) is moved away as a whole"
        switch mode {
        case .local?: return backup
        case nil: return "\(backup). If the graph is synced, \(join). Keep that one"
        // The engine finishes a rebuild before anything else, so it sends nothing.
        case .synced? where isUnfinished:
            let edits = switch unsent {
            case 0?: "Every change is uploaded, so"
            case let count?:
                "\(count >= LogStore.mostUnsentCounted ? "At least " : "")\(count) "
                    + "change\(count == 1 ? " isn't" : "s aren't") uploaded. What "
                    + "\(count == 1 ? "it says is" : "they say is") only in this directory, and no "
                    + "command can send it from there now, so keep the directory. The rest is in "
                    + "the bucket:"
            case nil:
                "What isn't uploaded is only in this directory, and no command can send it from "
                    + "there now, so keep the directory. The rest is in the bucket:"
            }
            return "\(edits) \(join)"
        case .synced?:
            return "\(shellCommand("ge sync repair", shellQuoted(directory))) sends what only this "
                + "device has, as far as it can be read, while the sync service runs. After that, "
                + "\(join). Keep that one"
        }
    }
}
