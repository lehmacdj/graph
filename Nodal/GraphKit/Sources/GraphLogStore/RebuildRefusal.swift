import GraphStore

/// How a rebuild leaves the graph that it can't finish, and how the edits in it can be kept.
public struct RebuildRefusal: Equatable, Sendable, CustomStringConvertible {
    /// A change that isn't needed, but whose bytes SQLite can't read.
    struct Unreadable: Equatable {
        let change: String
        /// Whether the bucket has it: this device has sent it, or received it.
        let isSent: Bool
    }

    let directory: String
    /// Whether the tables are empty or incomplete already.
    let isUnfinished: Bool
    /// Whether nothing but another copy of the graph helps, as opposed to an update of the
    /// program, say, or free space.
    let isDamage: Bool
    /// Whether that is so because of a change that is needed.
    let isLogDamaged: Bool
    /// Nil if it can't be read.
    let mode: LogStore.Mode?
    /// How many changes aren't uploaded, counted in the log itself. Nil if that isn't certain.
    let unsent: Int?
    let unreadable: [Unreadable]

    public var description: String {
        let state = isUnfinished
            ? "This graph is only partly rebuilt from its log. It can be read, but is incomplete, "
                + "and can't be changed until a rebuild succeeds. That failed now"
            : "The graph wasn't rebuilt, and is as it was before"
        let texts = [state, "Keep the directory \(directory)"]
        return (isDamage ? texts + [help] + unreadableChanges : texts).joined(separator: ". ")
    }

    private var help: String {
        let backup = (isLogDamaged
            ? "Nothing repairs a damaged log" : "Nothing repairs in place what is damaged in it")
            + ", so only a backup can take its place, which lacks what was edited since it was made"
        let join = "this device can receive the graph again with ge sync join, once that directory "
            + "is moved away as a whole. Keep it there too"
        func command(_ name: String) -> String { shellCommand(name, shellQuoted(directory)) }
        switch mode {
        case .local?: return backup
        case nil: return "\(backup). If the graph is synced, \(join)"
        // The engine finishes a rebuild before anything else, so it sends nothing.
        case .synced? where isUnfinished:
            let edits = switch unsent {
            case 0?: "Every change is uploaded, so"
            case 1?: "1 change isn't uploaded. What it says is \(onlyHere)"
            case let count?: "\(count) changes aren't uploaded. What they say is \(onlyHere)"
            case nil: "Changes may not be uploaded. What they say is \(onlyHere)"
            }
            return "\(edits) \(join)"
        case .synced?:
            return "\(command("ge sync repair")) sends what only this device has, as far as it can "
                + "be read, while the sync service runs. If the graph isn't set up to sync on this "
                + "device, \(command("ge sync add")) comes first. After that, \(join)"
        }
    }

    private var onlyHere: String {
        "only in this directory, and no command can send it from there now. The rest is in the "
            + "bucket:"
    }

    /// Which they are, and what brings them back. A repair only sends: it never replaces what
    /// this device holds.
    private var unreadableChanges: [String] {
        [true, false].compactMap { isSent in
            let names = unreadable.filter { $0.isSent == isSent }.map(\.change)
            if names.isEmpty { return nil }
            let isOne = names.count == 1
            let more = names.count > 3 ? " and \(names.count - 3) more" : ""
            let what = (isOne ? "The change " : "The changes ")
                + names.prefix(3).joined(separator: ", ") + more
                + ", which \(isOne ? "waits or is" : "wait or are") invalid, can't be read here"
            guard mode == .synced else { return what }
            return isSent
                ? "\(what). The bucket has \(isOne ? "it" : "them"), so joining again brings "
                    + "\(isOne ? "it" : "them") back, and a repair doesn't"
                // A repair or a merge that isn't finished counts received changes as not sent too.
                : "\(what), and may not be uploaded. Then neither a repair nor joining again "
                    + "brings \(isOne ? "it" : "them") back"
        }
    }
}
