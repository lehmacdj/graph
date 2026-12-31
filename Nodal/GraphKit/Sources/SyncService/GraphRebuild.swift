import Foundation
import GraphEncryption
import GraphLogStore
import GraphStore
import GraphSync

/// Makes a new graph of what can be read of a damaged one, and says what is missing in it and how
/// it takes the place of the old one
/// (docs/storage-sync-next/rebuilding-and-recovery.md, Rebuilding).
struct GraphRebuild {
    let context: ServiceContext

    private func say(_ text: String) { context.output(text) }
    private func count(_ number: Int, _ what: String) -> String { GraphStatus.count(number, what) }
    private func warn(_ text: String) { context.errorOutput("warning: \(text)") }

    /// - Returns: the exit code, which isn't 0 if something is lost.
    func rebuild(_ path: String, into target: String) async throws -> Int32 {
        try checkGraph(at: path)
        let old = URL(filePath: path, directoryHint: .isDirectory)
        let new = URL(filePath: target, directoryHint: .isDirectory)
        try context.places.check(new)
        // Without it, this saves the graph all the same.
        let configuration = (try? context.configuration.load()) ?? ServiceConfiguration()
        let entry = configuration.graph(directory: path)
        let made = try await context.interruptible("No graph was made at \(target)") { [context] in
            try await LogStore.rebuild(
                old, into: new, graph: entry?.graphID, options: context.storeOptions,
                onWarning: { context.errorOutput("warning: \($0)") },
                onBegin: { (context.showProgress ?? context.output)("Reading the log of \(path)") })
        }
        say("Made a graph at \(target) of what can be read of \(path): \(count(made.changes, "change")) "
            + "and \(count(made.files, "file"))")
        if let warning = context.places.warning(for: new) { warn(warning) }
        // Another graph can have been there before, or the id is damaged.
        let settings = entry.flatMap { $0.graphID == made.graph ? $0 : nil }
        switch made.idIsFrom {
        case _ where made.otherGraph != nil:
            let recorded = made.idIsFrom == .database ? made.graph : made.otherGraph!
            say("The old database says that its graph is \(recorded.hex), but the graph that is set up "
                + "to sync at \(path) is \((entry?.graphID ?? made.graph).hex). The new one has the "
                + "id \(made.graph.hex)"
                + (made.idIsFrom == .database ? "" : ", since no program gives the other")
                + ". Find out which it is before you sync it, since that can't be undone. If it is the "
                + "other, give that id to ge sync join --merge (graph-id-differs)")
        case .database: break
        case .caller:
            say("The old database doesn't say the id of its graph. The new one has the id "
                + "\(made.graph.hex) of the graph that is set up to sync at \(path): check that it is "
                + "this graph before you go on (graph-id-from-settings)")
        case .new:
            say("The old database doesn't say the id of its graph, so the new one has another id, "
                + "\(made.graph.hex) (new-graph-id)")
        }
        let isSynced = made.mode == .synced
            || made.mode == nil && (made.remote != nil || settings != nil)
        sayWhatIsLost(made, isSynced: isSynced)
        if made.isOutdated {
            say("Another program has written into the old database meanwhile, so the new graph may "
                + "lack edits (changed-meanwhile). Keep the directory \(path). To get them too, end "
                + "what edits the graph there, and make another new graph")
        }
        if isSynced {
            // Otherwise the old graph could still take the place in the bucket.
            let pause = settings.flatMap { $0.pausedSince == nil ? $0 : nil }.map { _ in
                shellCommand("ge sync pause", shellQuoted(path))
            }
            sayHowToSync(
                made, path, target, configuration.syncCommand(target, made, settings), pause: pause)
        } else {
            say("Use the graph at \(target) from now on, and don't edit the one at \(path) any more"
                + whenToDelete(target, made))
        }
        return made.isWhole ? 0 : 1
    }

    /// One change can be a whole import, so that "1 change" alone would say too little.
    private func whatItDid(_ change: LostChange) -> String {
        guard let added = change.added else { return "nothing says any more how much it did" }
        let parts = [
            (added.nodes, count(added.nodes, "node")), (added.edges, count(added.edges, "edge")),
            (added.versionsOfData, count(added.versionsOfData, "version") + " of data"),
        ].filter { $0.0 > 0 }.map(\.1)
        return "it added at least \(parts.formatted(.list(type: .and).locale(english))), which the "
            + "tables of the old graph still have"
    }

    private func sayWhatIsLost(_ made: RebuiltGraph, isSynced: Bool) {
        let losses = made.losses
        if losses.count > 0 {
            let ids = losses.changes.count { $0.id != nil }
            say("\(count(losses.count, "change")) can't be read any more, so what they did is "
                + "missing in the new graph. The database still has the ids of \(shownNumber(ids)) of "
                + "them (change-lost)")
            let groups = Dictionary(grouping: losses.changes, by: \.isUploaded)
            let headings: [(isUploaded: Bool?, text: String)] = isSynced
                ? [
                    (false, "These aren't uploaded:"),
                    (nil, "These may not be uploaded:"),
                    (true, "These are uploaded, so the merge brings back what the bucket still has:"),
                ] : [(nil, "These are lost:")]
            for (isUploaded, text) in headings {
                guard let lost = groups[isUploaded] else { continue }
                say(([text] + lost.map { "  \($0.name): \(whatItDid($0))" }).joined(separator: "\n"))
            }
            if losses.unnamed > 0 {
                say("Nothing names \(shownNumber(losses.unnamed)) of them any more, or says how much "
                    + "they did"
                    + (isSynced ? ", so \(losses.unnamed == 1 ? "it" : "they") may not be uploaded" : ""))
            }
        }
        if losses.mayBeMore {
            say("Nothing says for sure how many changes the old log had, so more may be missing than "
                + "is said here (losses-unknown)")
        }
        if !losses.isEmpty {
            say("\(RebuildIntoError.sectionOfDocumentation) says how SQLite's own program may get out "
                + "more of them")
        }
        if !made.lostFiles.isEmpty {
            say((["Missing in the new graph: \(count(made.lostFiles.count, "file"))"]
                + made.lostFiles.map { "  \($0.path): \($0.reason)" }).joined(separator: "\n"))
        }
        if made.filesElsewhere > 0 {
            say("Not on this device, but the bucket should have them: "
                + count(made.filesElsewhere, "file"))
        }
        if made.wasJoining {
            say("The old graph was still reading its history, so its log has only a part of that")
        }
    }

    /// - Parameter event: what has to come before it besides.
    private func whenToDelete(
        _ target: String, _ made: RebuiltGraph, after event: String = ""
    ) -> String {
        if made.isOutdated { return "" }
        return ". Keep that directory until \(event)"
            + shellCommand("ge", shellQuoted(target), "-e", "fsck") + " finds nothing"
            + (made.isWhole ? "" : ", and as long as you may want what is lost")
    }

    /// - Parameter command: nil if nothing says which graph or bucket it was.
    /// - Parameter pause: what stops the old graph's syncing, if it isn't paused.
    private func sayHowToSync(
        _ made: RebuiltGraph, _ path: String, _ target: String, _ command: String?, pause: String?
    ) {
        if made.isBeforeFirstSync, let command {
            say("The new graph isn't synced yet, and the old one had uploaded nothing. This syncs the "
                + "new one instead:\n  " + [pause, command].compactMap(\.self).joined(separator: "\n  "))
            say("Don't edit the graph at \(path) any more"
                + whenToDelete(target, made, after: "everything is uploaded and "))
            return
        }
        if let command {
            say("The new graph isn't synced yet. This makes it a device of the graph again, and sends "
                + "what the bucket lacks:\n  \(command)")
        } else {
            say("The new graph isn't synced yet. ge sync join --merge makes it a device of the graph "
                + "again, and needs the graph's id and its bucket, which the old database doesn't say. "
                + "ge sync status shows them on another device")
        }
        say("Don't edit the graph at \(path) any more"
            + whenToDelete(target, made, after: "the merge has finished and "))
        if let device = made.device {
            let id = String(device.hex.prefix(6))
            say("After that, this takes the old directory's device out of the graph:\n  "
                + shellCommand("ge sync retire", shellQuoted(target), id)
                + "\nIf it says device-not-found, the bucket never had that device, and there is "
                + "nothing to take out")
        }
    }
}

extension ServiceConfiguration {
    /// What merges the new graph into the one that it was made of, or begins to sync it if the
    /// bucket has none.
    fileprivate func syncCommand(
        _ target: String, _ made: RebuiltGraph, _ entry: GraphConfiguration?
    ) -> String? {
        if !made.isBeforeFirstSync, made.idIsFrom == .new { return nil }
        let (command, words) = made.isBeforeFirstSync
            ? ("ge sync add", shellQuoted(target))
            : ("ge sync join --merge", "\(shellQuoted(target)) \(made.graph.hex)")
        // The entry can name a bucket to which the graph hasn't moved yet.
        guard let recorded = made.remote else {
            return entry.map { shellCommand(command, words, $0.remote.arguments) }
        }
        let remote = remote(recorded)
        // Otherwise nothing says whether it needs a region.
        guard graphs.contains(where: { $0.remote.bucketID == remote.bucketID }) else {
            return shellCommand(command, words, at: recorded)
        }
        return shellCommand(command, words, remote.arguments)
    }
}
