import Foundation
import GraphLogStore
import GraphStore
import Synchronization

/// The entry has changed since it was read, or names a graph that may not sync now. Whoever
/// starts an engine has to look at it again.
public struct EntryHasChanged: Error {}

extension GraphEntry {
    /// The step to a new place, which is part of starting an engine
    /// (docs/storage-sync/rebuilding-and-recovery.md, The place of a graph). Only for whoever
    /// holds the graph's engine lock and starts its engine next.
    ///
    /// If it throws, no engine may start. Once the database is where the request leads, the engine
    /// may, also if the request couldn't be removed: `removeRequest` tries that again. If it isn't
    /// there, since the request is about another database, the engine would never get as far as that,
    /// so this throws, and the next start tries again.
    /// - Parameter entry: as it was read under the engine lock.
    /// - Parameter willChange: called before the request is removed, with what the entry is then,
    ///   so that a service doesn't take that for a change by someone else.
    /// - Returns: what the entry is now, and why the request is still there.
    public func finishRequest(
        of store: LogStore, as entry: ConfiguredGraph,
        willChange: @Sendable (ConfiguredGraph) async -> Void = { _ in }
    ) async throws -> (entry: ConfiguredGraph, failure: (any Error)?) {
        guard let origin = entry.origin else { return (entry, nil) }
        var after = entry
        after.origin = nil
        let isDone = Mutex(false)
        do {
            try await change { [after] current in
                guard current == entry, !entry.isStopped else { throw EntryHasChanged() }
                // The step is not to outlast the entry that asks for it.
                try await flush()
                // Otherwise somebody has changed the entry since.
                if origin.to == entry.place, let remote = origin.to.remote {
                    try await store.go(
                        to: remote, of: origin.to.graph, key: origin.kind.key, from: origin.from,
                        as: origin.device)
                }
                isDone.withLock { $0 = true }
                await willChange(after)
                current = after
            }
        } catch where isDone.withLock({ $0 }) {
            guard try await store.syncState().place == entry.place else { throw error }
            return (entry, error)
        }
        return (after, nil)
    }

    /// Removes the request that `finishRequest` couldn't remove. For whoever runs the engine, after
    /// each cycle until this doesn't throw, also if the bucket can't be reached: until then, no repair
    /// can take the graph to another one, and a backup that takes the graph's place would follow to
    /// the new one by itself.
    /// - Parameter entry: as `finishRequest` returned it.
    /// - Parameter willChange: as for `finishRequest`.
    /// - Returns: what the entry is now.
    public func removeRequest(
        of store: LogStore, as entry: ConfiguredGraph,
        willChange: @Sendable (ConfiguredGraph) async -> Void = { _ in }
    ) async throws -> ConfiguredGraph {
        var after = entry
        after.origin = nil
        try await change { [after] current in
            guard current == entry, try await store.syncState().place == entry.place else {
                throw EntryHasChanged()
            }
            await willChange(after)
            current = after
        }
        return after
    }
}

/// The configuration names another place than the database. No engine makes a request then.
public struct RemoteHasChanged: Error, Sendable, Equatable, CustomStringConvertible, LocalizedError {
    var directory: URL
    var recorded: GraphPlace
    var configured: GraphPlace
    var isSynced: Bool
    /// Whether the graph is still incomplete, so that it can't go anywhere.
    var isJoining: Bool
    /// If either is so, the graph can only get to another place as a new device.
    var isRetired, isRefused: Bool

    /// Nil if the places are the same.
    public init?(_ directory: URL, _ state: SyncState, configured: GraphPlace) {
        guard state.place != configured else { return nil }
        self.init(
            directory: directory, recorded: state.place, configured: configured,
            isSynced: state.mode == .synced, isJoining: state.maintenance == .joining,
            isRetired: state.isRetired, isRefused: state.isRefused)
    }

    init(
        directory: URL, recorded: GraphPlace, configured: GraphPlace, isSynced: Bool,
        isJoining: Bool, isRetired: Bool, isRefused: Bool
    ) {
        (self.directory, self.recorded, self.configured) = (directory, recorded, configured)
        (self.isSynced, self.isJoining) = (isSynced, isJoining)
        (self.isRetired, self.isRefused) = (isRetired, isRefused)
    }

    static let code = "(remote-changed)"

    /// Whether what an engine recorded is one.
    static func isOne(_ error: String) -> Bool { error.hasSuffix(code) }

    /// Without the code. `ge` says the same (DAL/Log/SyncWarnings.hs).
    /// - Parameter waiting: what isn't sent.
    func text(waiting: String = "") -> String {
        let isSame = recorded.graph == configured.graph
        let word = shellQuoted(directory.path)
        let add = shellCommand("ge sync add", word, at: recorded.remote)
        var text = isSame ? "this graph" : "this graph, \(recorded.graph.hex),"
        text += !isSynced ? " isn't synced, but its configuration names "
            : recorded.remote.map { " syncs with \($0), but its configuration names " }
            ?? " doesn't say which bucket it syncs with, and its configuration names "
        text += (isSame ? configured.remote.map { "\($0)" } : nil) ?? "\(configured)"
        text += ". Nothing is sent or received\(waiting). "
        if isJoining {
            return text + "This device hasn't read the whole history of its graph yet, so the graph "
                + "can't go there. If the configuration is wrong, \(add) corrects it. Otherwise stop "
                + "its syncing with \(shellCommand("ge sync pause", word)), quit the programs that "
                + "have it open, move the directory away, and join the other one again. Nothing is "
                + "lost then, since nothing was written here"
        }
        if isSame, isSynced, !isRetired, !isRefused {
            return text + "If the graph was moved there, \(shellCommand("ge sync repair", word)) moves this "
                + "copy too"
                + (recorded.remote == nil ? "" : ". If it is to stay where it is, \(add) corrects the "
                    + "configuration")
        }
        let merge = shellCommand(
            "ge sync join --merge", word, configured.graph.hex, at: configured.remote)
        if isSame, isRetired {
            return text + "This device is retired, so it can go there only as a new device. If the "
                + "graph was moved there, \(merge) does that"
                + (recorded.remote == nil ? "" : ". If it is to stay where it is, \(add) corrects the "
                    + "configuration, and then \(shellCommand("ge sync rejoin", word)) makes it a new "
                    + "device")
        }
        return text + "If it was merged into the graph there, \(merge) merges this copy too"
            + (isSame ? "" : ". If it is to sync as a graph of its own, \(add) does that")
    }

    public var description: String {
        let text = text()
        return "\(text.prefix(1).uppercased())\(text.dropFirst()) \(Self.code)"
    }
    public var errorDescription: String? { description }
}

extension SyncState {
    /// Whether another copy of the graph was in the bucket first. Then nothing was sent from here.
    var isRefused: Bool {
        isFirstSyncPending && lastErrors.contains { $0.contains(GraphAlreadyExists.code) }
    }
}

extension GraphOrigin {
    /// Whether it is about a database in this state, which hasn't gone yet (`LogStore.go`).
    package func fits(_ state: SyncState) -> Bool {
        from == state.place && device == state.device && state.maintenance != .joining
    }

    /// What asks for the same in this directory.
    func command(_ directory: URL) -> String {
        let word = shellQuoted(directory.path)
        return switch kind {
        case .move: shellCommand("ge sync repair", word, at: to.remote)
        case .merge: shellCommand("ge sync join --merge", word, to.graph.hex, at: to.remote)
        }
    }

    package var what: String {
        switch kind {
        case .move:
            "a move of this graph from \(from.remote.map { "\($0)" } ?? "no bucket") to "
                + "\(to.remote.map { "\($0)" } ?? "no bucket")"
        case .merge:
            "a merge of this graph, \(from.graph.hex), which "
                + (from.remote.map { "syncs with \($0)" } ?? "isn't synced") + ", into \(to)"
        }
    }

    /// What isn't finished, and what finishes it, without a code. It is also true once the graph is at
    /// its new place and only the request is left, which nobody but the service can tell why.
    /// - Parameter isStopped: whether the graph is paused or has a recovery's mark.
    func text(_ directory: URL, isStopped: Bool) -> String {
        "\(what) isn't finished yet. " + (isStopped
            ? "\(shellCommand("ge sync resume", shellQuoted(directory.path))) starts syncing "
                + "again, which finishes it"
            : "The sync service finishes it, and its log has the reason if that takes long")
    }
}
