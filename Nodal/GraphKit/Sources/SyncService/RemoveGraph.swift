import Darwin
import Foundation
import GraphLogStore
import GraphStore
import GraphSync

/// Removing a graph from this device (commands-and-configuration.md, Removing a graph from this device).
/// Nothing that may be only here is deleted before the user has typed the graph's name.
extension GraphActions {
    private var name: String { store.directory.lastPathComponent }

    /// Sends everything and retires this device, if the graph is synced, and then deletes the graph here.
    /// - Returns: what came of it, for the user. It is too late for a question or an error then.
    public func remove() async throws -> String {
        var wasRetired: Bool?
        do {
            let start = try await store.syncState()
            wasRetired = start.isRetired
            return try await remove(from: start)
        } catch {
            let isRetiredNow = (try? await store.syncState().isRetired) == true && wasRetired == false
            throw failure(unreadable(error) ?? error, isRetiredNow: isRetiredNow)
        }
    }

    private func remove(from start: SyncState) async throws -> String {
        try await checkRemovable(start)
        // Why it isn't known that the bucket has everything. Nil once a listing has confirmed it.
        var doubt: String? = start.isRetired
            ? "This device was retired before, so it can't compare anything with the bucket. To be sure, "
                + "let it rejoin first: \(shellCommand("ge sync rejoin", shellQuoted(path)))"
            : nil
        var retires = true
        while true {
            var state = try await store.syncState()
            let isSynced = state.mode == .synced && !state.isFirstSyncPending
            if isSynced, !state.isRetired, retires { doubt = try await retire() }
            let agreed = try await store.onlyHere()
            if !agreed.isNothing || isSynced && doubt != nil {
                guard let confirm = context.confirmByName else { throw ServiceError.needsConfirmation }
                guard await confirm(question(agreed, state, doubt), name) else { throw ServiceError.declined }
                state = try await store.syncState()
                if isSynced, !state.isRetired, retires {
                    // Once is enough, since another device can do it.
                    retires = false
                    await retireAnyway()
                }
            }
            if Task.isCancelled { throw ServiceError.interrupted("Nothing was removed") }
            if let text = try await takeAway(givingUp: agreed) { return text }
            // More is only here by now.
        }
    }

    private func checkRemovable(_ state: SyncState) async throws {
        if let maintenance = state.maintenance, maintenance != .joining {
            throw GraphStoreError.inMaintenance(maintenance)
        }
        let configuration = try context.configuration.load()
        let entry = configuration.graph(directory: path)?.graph
        try entry?.checkNothingWaits(store.directory)
        try entry?.checkNotStopped(store.directory)
        let folder = store.directory.deletingLastPathComponent().path
        if access(folder, W_OK) != 0 { throw GraphStoreError.fileSystem(path: folder, errno: errno) }
    }

    /// Retires this device once everything is sent.
    /// - Returns: why it isn't known that the bucket has everything, or nil if it has.
    private func retire() async throws -> String? {
        do {
            let outcome = try await request(
                .retireThis(isForced: false), patience: context.patience, offersForce: false)
            if case .retiredThis(let left) = outcome, left.check != .byAnother { return nil }
            return "Another device or another program retired this one meanwhile"
        } catch DeviceRequestError.notSent(_, _, _, _, let reason) {
            return reason
        } catch DeviceRequestError.gaveUp(let reason) {
            return reason
        } catch LogStoreError.bucketLacksChanges {
            return "A repair of the bucket sends what it lacks"
        } catch LogStoreError.lostChangesMayBeUnsent {
            return "A rebuild of this graph gets back what the bucket has of the lost changes"
        } catch LogStoreError.listingNeedsUpgrade {
            return "A newer version of this program has written to the bucket, so this one can't tell whether "
                + "the bucket lacks anything (upgrade-needed)"
        } catch let error as LogStoreError {
            guard case .unsentMarksNotMended = error else { throw error }
            return error.description
        }
    }

    /// So that the other devices don't go on showing this one. The user has agreed to what is lost, so it
    /// isn't worth a long wait.
    private func retireAnyway() async {
        do {
            _ = try await request(
                .retireThis(isForced: true), patience: min(context.patience, .seconds(20)), offersForce: false)
        } catch {
            progress("This device couldn't be retired: \(describe(error))")
        }
    }

    /// What to say of a graph that stays. `error` doesn't know that this device is retired by now.
    private func failure(_ error: any Error, isRetiredNow: Bool) -> any Error {
        guard isRetiredNow else { return error }
        let stays = "\(name) stays on this device, which doesn't sync it any more, since it is retired. "
            + "\(shellCommand("ge sync rejoin", shellQuoted(path))) lets it sync again"
        switch error {
        case is CancellationError, ServiceError.declined, ServiceError.interrupted:
            return ServiceError.interrupted(stays)
        case RecoveryError.serviceBusy:
            return RemovalFailure("\(stays). It wasn't deleted, since another program still syncs or changes "
                + "it. Try again later (sync-service-busy)")
        default:
            return RemovalFailure("\(stays). It wasn't deleted: \(describe(error))")
        }
    }

    /// Nil if `error` is about something else than damage.
    private func unreadable(_ error: any Error) -> RemovalFailure? {
        guard let damage = LogStoreError.damage(shownBy: error) else { return nil }
        let text = "\(name) wasn't removed. Its database can't be read, so nobody can tell what is only on this "
            + "device: "
        guard (try? context.configuration.load())?.graph(directory: path) != nil else {
            return RemovalFailure(text + describe(error))
        }
        return RemovalFailure(text + "\(damage). \(shellCommand("ge sync rebuild", shellQuoted(path))) repairs it or "
            + "says what helps. After that it can be removed")
    }

    private func question(_ here: OnlyHere, _ state: SyncState, _ doubt: String?) -> String {
        if here.isUnsynced {
            return (state.mode == .synced
                ? "Nothing of \(name) has been sent to the bucket" : "\(name) isn't synced")
                + ", so this may be the only copy of it. If you go on, it is deleted for good."
        }
        let unsent = DeviceRequest.unsent(here.unsent, here.files)
        return [
            unsent.map { "\($0) only on this device" },
            here.missing > 0
                ? "The bucket lacks \(here.missing == 1 ? "1 change" : "\(here.missing) changes") that this "
                    + "device holds, maybe as the only one" : nil,
            here.isRepairing ? "The repair of the bucket hasn't ended, so more can be only here" : nil,
            here.hasLost
                ? "Damage took changes out of this device's log, and it isn't known whether they were sent "
                    + "(log-incomplete)" : nil,
            here.isNothing
                ? "As far as this device knows, everything was sent, but nothing has confirmed that" : nil,
            doubt.map { "The reason: \($0)" },
            "If you go on, what is only here is lost for good.",
        ].compactMap(\.self).joined(separator: ". ")
    }

    /// Deletes the graph.
    /// - Returns: what came of it. Nil if more is only here than what the user gave up, so that nothing
    ///   was done.
    private func takeAway(givingUp agreed: OnlyHere) async throws -> String? {
        do { return try await takeAwayIfAgreed(agreed) } catch is MoreIsOnlyHere { return nil }
    }

    private func takeAwayIfAgreed(_ agreed: OnlyHere) async throws -> String? {
        var text: String?
        try await recovery.remove {
            try Task.checkCancellation()
            let state = try await store.syncState()
            let here = try await store.beginRemoval(givingUp: agreed)
            guard here.isWithin(agreed) else { throw MoreIsOnlyHere() }
            let removed: RemovedGraph
            do {
                removed = try await store.hide()
            } catch {
                try LogStore.takeBackRemoval(at: store.directory)
                throw error
            }
            text = end(of: removed, here, state)
        }
        return text
    }

    /// Finishes what can't be taken back any more.
    private func end(of removed: RemovedGraph, _ here: OnlyHere, _ state: SyncState) -> String {
        var sentences = ["\(name) is removed from this device"]
        if !here.isUnsynced {
            if let unsent = DeviceRequest.unsent(here.unsent, here.files) {
                sentences.append("\(unsent) lost that only it had")
            }
            sentences.append("The bucket keeps the graph, and its key and the bucket's credentials stay, so you "
                + "can join it again")
            if !state.isRetired {
                sentences.append("The other devices go on showing this one. Retire it from one of them")
            }
        }
        do {
            sentences += try context.delete(removed)
        } catch {
            sentences.append("Not all of its files are deleted yet. Nodal goes on with that when it starts "
                + "next: \(describe(error))")
        }
        do {
            try context.forgetRemoved(in: removed.directory.deletingLastPathComponent())
        } catch {
            sentences.append("Its sync settings aren't deleted yet. Nodal goes on with that when it starts "
                + "next: \(describe(error))")
        }
        return sentences.joined(separator: ". ")
    }
}

private struct MoreIsOnlyHere: Error {}

private struct RemovalFailure: LocalizedError, CustomStringConvertible {
    let description: String
    var errorDescription: String? { description }

    init(_ description: String) { self.description = description }
}

extension ServiceContext {
    /// - Returns: what the user has to know.
    fileprivate func delete(_ removed: RemovedGraph) throws -> [String] {
        let others = try removed.delete()
        if others.isEmpty { return [] }
        return ["Files that aren't the graph's stay in \(removed.directory.path): "
            + others.joined(separator: ", ")]
    }

    /// Removes the entries of graphs that have got a hidden name, and the engine's files for them. An entry
    /// can name another graph than its folder held, so the mark and the path tell.
    fileprivate func forgetRemoved(in folder: URL) throws {
        func isRemoved(_ entry: GraphConfiguration) -> Bool {
            entry.recoveries.contains { $0.kind == .removal }
                && realPath(entry.url.deletingLastPathComponent().path) == realPath(folder.path)
                && access(entry.directory, F_OK) != 0 && errno == ENOENT
        }
        guard try configuration.load().graphs.contains(where: isRemoved) else { return }
        try configuration.change { configuration in
            for entry in configuration.graphs where isRemoved(entry) {
                let cache = cache(of: entry)
                if FileManager.default.fileExists(atPath: cache.path) {
                    try FileManager.default.removeItem(at: cache)
                }
                configuration.remove(entry.directory)
            }
        }
    }

    /// Finishes the removals that were interrupted once the graph had its hidden name, and takes the
    /// others back. Only before anything uses the graphs.
    /// - Parameter folder: that of the graphs.
    /// - Returns: the graphs that can be used again, and what the user has to know.
    func endRemovals(in folder: URL) async -> (takenBack: [URL], problems: [String]) {
        var (takenBack, problems) = ([URL](), [String]())
        let names = (try? FileManager.default.contentsOfDirectory(atPath: folder.path)) ?? []
        for name in names.sorted() where !name.hasPrefix(".") {
            let graph = folder.appending(path: name, directoryHint: .isDirectory)
            guard LogStore.isBeingRemoved(at: graph) else { continue }
            do {
                guard let lock = try await EngineLock.tryAcquire(graph: graph) else { continue }
                defer { withExtendedLifetime(lock) {} }
                try LogStore.takeBackRemoval(at: graph)
                takenBack.append(graph)
            } catch {
                problems.append(describe(error))
            }
        }
        for removed in RemovedGraph.all(in: folder) {
            do {
                problems += try delete(removed)
            } catch {
                problems.append("A graph that is removed from this device isn't deleted yet: \(describe(error))")
            }
        }
        do {
            try forgetRemoved(in: folder)
        } catch {
            problems.append("The sync settings of a graph that is removed from this device aren't deleted yet: "
                + describe(error))
        }
        return (takenBack, problems)
    }
}
