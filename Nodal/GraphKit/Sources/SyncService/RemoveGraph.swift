import Darwin
import Foundation
import GraphLogStore
import GraphStore
import GraphSync

/// That of macOS, or a stand-in for tests.
public struct Trash: Sendable {
    /// Throws if the disk of a folder has none.
    var check: @Sendable (URL) throws -> Void
    /// Gives the place where the folder is then, whose name can be another one.
    var move: @Sendable (URL) throws -> URL?

    public static let system = Trash(
        check: {
            // A disk from which nothing was deleted yet lacks its folder until then.
            _ = try FileManager.default.url(
                for: .trashDirectory, in: .userDomainMask, appropriateFor: $0, create: true)
        },
        move: {
            var place: NSURL?
            try FileManager.default.trashItem(at: $0, resultingItemURL: &place)
            return place as URL?
        })

    /// Whether a folder is in the Trash of whichever disk it is on.
    public static func contains(_ folder: URL) -> Bool {
        var place = FileManager.URLRelationship.other
        // .userDomainMask would mean that of the home directory only
        try? FileManager.default.getRelationship(&place, of: .trashDirectory, in: [], toItemAt: folder)
        return place == .contains
    }
}

/// Removing a graph from this device (commands-and-configuration.md, Removing a graph from this device).
/// Nothing that may be only here is given up before the user has typed the graph's name.
extension GraphActions {
    private var name: String { store.directory.lastPathComponent }

    /// Sends everything and retires this device, if the graph is synced, and then deletes the graph here, or
    /// moves it to the Trash.
    /// - Returns: what came of it, for the user. It is too late for a question or an error then.
    public func remove() async throws -> String {
        var wasRetired: Bool?
        var sending: Sending?
        do {
            let start = try await store.syncState()
            wasRetired = start.isRetired
            return try await remove(from: start, &sending)
        } catch {
            let isRetiredNow = (try? await store.syncState().isRetired) == true && wasRetired == false
            var (error, stillSends) = (error, String?.none)
            if let sending {
                let came: String
                do {
                    // In a task of its own, since this one may be cancelled.
                    came = try await Task { try await takeBack(sending) }.value
                } catch {
                    came = "Large files may still be sent over mobile data, since that couldn't be taken back: "
                        + describe(error)
                    stillSends = came
                }
                if isRetiredNow {
                    // It sends nothing then.
                    stillSends = nil
                } else if let stop = stopped(error, came) {
                    (error, stillSends) = (stop, nil)
                }
            }
            let shown = failure(unreadable(error) ?? error, isRetiredNow: isRetiredNow)
            throw stillSends.map { RemovalFailure("\(describe(shown)). \($0)") } ?? shown
        }
    }

    /// That this removal lets large files go over any connection, which ends with it.
    private struct Sending {
        var permission: LogStore.SendingPermission
        let before: OnlyHere
    }

    /// - Returns: a sentence about what came of it.
    private func takeBack(_ sending: Sending) async throws -> String {
        try await store.takeBack(sending.permission)
        let isOver = "Large files are sent only over Wi-Fi again"
        // Damage can keep this from being known, and is what the user is told of then.
        guard let here = try? await store.onlyHere() else { return isOver }
        if here.isNothing { return "Everything was sent by then" }
        // Wi-Fi may not be all that they lack, such as if the bucket refuses them.
        return (sending.before.isWithin(here) ? "Nothing was sent completely by then" : "Some of it was sent by then")
            + ". \(isOver)"
    }

    /// - Parameter came: what came of the sending that the user had begun.
    /// - Returns: nil if it isn't the user who stopped the removal.
    private func stopped(_ error: any Error, _ came: String) -> ServiceError? {
        switch error {
        case is CancellationError: .interrupted("\(name) stays on this device. \(came)")
        case ServiceError.interrupted(let what): .interrupted("\(what). \(came)")
        case ServiceError.declined: .graphStays("\(name) stays on this device. \(came)")
        default: nil
        }
    }

    /// Why it isn't known that the bucket has everything.
    private enum Doubt {
        /// Nothing else is known to be in the way.
        case waitsForWiFi(EngineActivity.Held)
        case other(String)
    }

    private func remove(from start: SyncState, _ sending: inout Sending?) async throws -> String {
        try await checkRemovable(start)
        // Nil once a listing has confirmed that it has.
        var doubt: Doubt? = start.isRetired
            ? .other("This device was retired before, so it can't compare anything with the bucket. To be sure, "
                + "let it rejoin first: \(shellCommand("ge sync rejoin", shellQuoted(path)))")
            : nil
        var retires = true
        while true {
            var state = try await store.syncState()
            let isSynced = state.mode == .synced && !state.isFirstSyncPending
            if isSynced, !state.isRetired, retires { doubt = try await retire() }
            let agreed = try await store.onlyHere()
            var held: EngineActivity.Held?
            if case .waitsForWiFi(let files) = doubt, retires, !state.isRetired {
                // It was sent meanwhile.
                if agreed.isNothing { continue }
                // Otherwise it would be untrue that nothing is lost once they are sent.
                let isAll = !agreed.hasLost && agreed.missing == 0 && (!agreed.isRepairing || files.isRestOfRepair)
                held = isAll ? files : nil
            }
            if !agreed.isNothing || isSynced && doubt != nil {
                guard let confirm = context.confirmByName else { throw ServiceError.needsConfirmation }
                switch await confirm(
                    question(agreed, state, doubt, held), name,
                    held == nil ? [] : ["Send over mobile data, then remove", "Wait for Wi-Fi"])
                {
                case .name: break
                case .other(0):
                    let permission = try await store.sendAnywhere(after: sending?.permission)
                    sending = Sending(permission: permission, before: sending?.before ?? agreed)
                    continue
                case .other:
                    throw ServiceError.graphStays("\(name) stays on this device. Its large files are sent once "
                        + "this device is on Wi-Fi\(Self.whileOpen). After that, \(name) can be removed")
                case nil: throw ServiceError.declined
                }
                state = try await store.syncState()
                if isSynced, !state.isRetired, retires {
                    // What came while the question was open can still be sent.
                    guard try await store.onlyHere().isWithin(agreed) else { continue }
                    // Once is enough, since another device can do it.
                    retires = false
                    await retireAnyway()
                    if try await store.syncState().isRetired {
                        doubt = .other("This device is retired by now, so it sends nothing more")
                    }
                }
            }
            if Task.isCancelled { throw ServiceError.interrupted("Nothing was removed") }
            if let text = try await takeAway(givingUp: agreed) { return text }
            // More is only here by now.
        }
    }

    #if os(iOS) && !targetEnvironment(macCatalyst)
    private static let whileOpen = " while Nodal is open"
    #else
    private static let whileOpen = ""
    #endif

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
        do {
            try context.trash?.check(store.directory)
        } catch {
            throw RemovalFailure("\(name) wasn't removed, since its disk has no Trash that it can go to: "
                + "\(describe(error)). Nothing was changed")
        }
    }

    /// Retires this device once everything is sent.
    /// - Returns: why it isn't known that the bucket has everything, or nil if it has.
    private func retire() async throws -> Doubt? {
        do {
            let outcome = try await request(
                .retireThis(isForced: false), patience: context.patience, isForRemoval: true)
            if case .retiredThis(let left) = outcome, left.check != .byAnother { return nil }
            return .other("Another device or another program retired this one meanwhile")
        } catch DeviceRequestError.notSent(_, _, _, _, let reason, let held) {
            return held.map(Doubt.waitsForWiFi) ?? .other(reason)
        } catch DeviceRequestError.gaveUp(let reason) {
            return .other(reason)
        } catch LogStoreError.bucketLacksChanges {
            return .other("A repair of the bucket sends what it lacks")
        } catch LogStoreError.lostChangesMayBeUnsent {
            return .other("A rebuild of this graph gets back what the bucket has of the lost changes")
        } catch LogStoreError.listingNeedsUpgrade {
            return .other("A newer version of this program has written to the bucket, so this one can't tell "
                + "whether the bucket lacks anything (upgrade-needed)")
        } catch let error as LogStoreError {
            guard case .unsentMarksNotMended = error else { throw error }
            return .other(error.description)
        }
    }

    /// So that the other devices don't go on showing this one. The user has agreed to what is lost, so it
    /// isn't worth a long wait.
    private func retireAnyway() async {
        do {
            _ = try await request(
                .retireThis(isForced: true), patience: min(context.patience, .seconds(20)), isForRemoval: true)
        } catch {
            progress("This device couldn't be retired: \(describe(error))")
        }
    }

    /// What to say of a graph that stays. `error` doesn't know that this device is retired by now.
    private func failure(_ error: any Error, isRetiredNow: Bool) -> any Error {
        let reason = (error as? TrashRefused)?.reason ?? error
        let isDone = context.trash == nil ? "deleted" : "moved to the Trash"
        guard isRetiredNow else {
            return error is TrashRefused ? RemovalFailure("\(name) wasn't \(isDone): \(describe(reason))") : error
        }
        let stays = "\(name) stays on this device, which doesn't sync it any more, since it is retired. "
            + "\(shellCommand("ge sync rejoin", shellQuoted(path))) lets it sync again"
        switch error {
        case is CancellationError, ServiceError.declined, ServiceError.interrupted, ServiceError.graphStays:
            return ServiceError.interrupted(stays)
        case RecoveryError.serviceBusy:
            return RemovalFailure("\(stays). It wasn't \(isDone), since another program still syncs or changes "
                + "it. Try again later (sync-service-busy)")
        default:
            return RemovalFailure("\(stays). It wasn't \(isDone): \(describe(reason))")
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

    /// - Parameter held: what waits for Wi-Fi, if that is all that is in the way.
    private func question(
        _ here: OnlyHere, _ state: SyncState, _ doubt: Doubt?, _ held: EngineActivity.Held?
    ) -> String {
        let reason: String? = switch doubt {
        case .waitsForWiFi: EngineActivity.Held.advice(store.directory)
        case .other(let text): text
        case nil: nil
        }
        let isKept = context.trash != nil
        if here.isUnsynced {
            return (state.mode == .synced
                ? "Nothing of \(name) has been sent to the bucket" : "\(name) isn't synced")
                + ", so this may be the only copy of it. If you go on, "
                + (isKept ? "its folder goes to the Trash. Once that is emptied, it is gone for good."
                    : "it is deleted for good.")
        }
        let unsent = DeviceRequest.unsent(here.unsent, here.files)
        let going = held == nil ? "If you go on" : "If you type the name instead"
        return [
            held.map { waiting($0, here) } ?? unsent.map { "\($0) only on this device" },
            here.missing > 0
                ? "The bucket lacks \(here.missing == 1 ? "1 change" : "\(here.missing) changes") that this "
                    + "device holds, maybe as the only one" : nil,
            here.isRepairing ? "The repair of the bucket hasn't ended, so more can be only here" : nil,
            here.hasLost
                ? "Damage took changes out of this device's log, and it isn't known whether they were sent "
                    + "(log-incomplete)" : nil,
            here.isNothing
                ? "As far as this device knows, everything was sent, but nothing has confirmed that" : nil,
            held == nil ? reason.map { "The reason: \($0)" } : nil,
            isKept
                ? "\(going), the graph's folder goes to the Trash. Once that is emptied, what is only here is "
                    + "lost for good."
                : "\(going), what is only here is lost for good.",
        ].compactMap(\.self).joined(separator: ". ")
    }

    /// What is only here and waits for Wi-Fi, each number said once, and that it isn't lost yet.
    private func waiting(_ held: EngineActivity.Held, _ here: OnlyHere) -> String {
        let only = DeviceRequest.unsent(here.unsent, here.files).map { "\($0) only on this device" }
        let count: Int, text: String
        if held.changes > 0, here.unsent == held.changes {
            count = here.unsent + here.files
            text = "\(only ?? ""), and \(count == 1 ? "waits" : "wait") for Wi-Fi because of \(held.largeFiles)"
        } else if here.unsent == 0, here.files == held.files {
            count = held.files
            text = "\(held.largeFiles) \(count == 1 ? "is" : "are") only on this device, and "
                + "\(count == 1 ? "waits" : "wait") for Wi-Fi"
        } else {
            count = here.unsent + here.files + held.files
            // What a repair sends again isn't only here.
            text = only.map { $0 + (here.isRepairing ? ". " : ". Of these, ") }.map { "\($0)\(held)" } ?? "\(held)"
        }
        return "\(text). \(EngineActivity.whatIsMobileData) Nothing is lost if you send "
            + "\(count == 1 ? "it" : "them") now, or if you wait for Wi-Fi and remove the graph after that"
    }

    /// Deletes the graph, or moves it to the Trash.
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
            if let trash = context.trash {
                let folder = URL(filePath: realPath(store.directory.path)).deletingLastPathComponent()
                guard let moved = try await store.moveAway(givingUp: agreed, {
                    do {
                        let place = try trash.move($0)
                        if access($0.path, F_OK) == 0 { throw StillThere(path: $0.path) }
                        return place
                    } catch { throw TrashRefused(reason: error) }
                }) else { throw MoreIsOnlyHere() }
                text = end(inTrash: moved.place, from: folder, moved.here, state)
                return
            }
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

    private func end(inTrash place: URL?, from folder: URL, _ here: OnlyHere, _ state: SyncState) -> String {
        var sentences = ["\(name) is removed from this device"]
        sentences.append("Its folder is in the Trash now" + (place.map { ": \($0.path)" } ?? ""))
        if !here.isUnsynced {
            if let unsent = DeviceRequest.unsent(here.unsent, here.files) { sentences.append("\(unsent) only there") }
            sentences += whatStays(state)
        }
        do {
            try context.forgetRemoved(in: folder)
        } catch {
            sentences.append("Its sync settings couldn't be deleted: \(describe(error)). "
                + "\(shellCommand("ge sync forget", shellQuoted(path))) deletes them")
        }
        return sentences.joined(separator: ". ")
    }

    private func whatStays(_ state: SyncState) -> [String] {
        ["The bucket keeps the graph, and its key and the bucket's credentials stay, so you can join it again"]
            + (state.isRetired ? [] : ["The other devices go on showing this one. Retire it from one of them"])
    }

    /// Finishes what can't be taken back any more.
    private func end(of removed: RemovedGraph, _ here: OnlyHere, _ state: SyncState) -> String {
        var sentences = ["\(name) is removed from this device"]
        if !here.isUnsynced {
            if let unsent = DeviceRequest.unsent(here.unsent, here.files) {
                sentences.append("\(unsent) lost that only it had")
            }
            sentences += whatStays(state)
        }
        do {
            try removed.delete()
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

private struct TrashRefused: Error {
    let reason: any Error
}

private struct StillThere: LocalizedError, CustomStringConvertible {
    let path: String
    var description: String { "macOS reported no error, but the folder is still at \(path)" }
    var errorDescription: String? { description }
}

private struct RemovalFailure: LocalizedError, CustomStringConvertible {
    let description: String
    var errorDescription: String? { description }

    init(_ description: String) { self.description = description }
}

extension GraphConfiguration {
    /// Whether only the entry is left of a graph that was being removed from this device. It can name
    /// another graph than its folder held, so the mark and the path tell.
    public var isLeftByARemoval: Bool {
        recoveries.contains { $0.kind == .removal } && access(directory, F_OK) != 0 && errno == ENOENT
    }
}

extension ServiceContext {
    /// Removes the entries of graphs that have got a hidden name, and the engine's files for them.
    fileprivate func forgetRemoved(in folder: URL) throws {
        func isRemoved(_ entry: GraphConfiguration) -> Bool {
            entry.isLeftByARemoval
                && realPath(entry.url.deletingLastPathComponent().path) == realPath(folder.path)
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
                try removed.delete()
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
