import Foundation
import GraphLogStore
import GraphStore

/// Retires a device, or lets this one rejoin, for a program that waits for it
/// (docs/storage-sync/retiring-pausing-and-rejoining.md). The graph's engine
/// does the work, in whatever process it runs, and is asked through the database.
///
/// `run` waits for the engine. A test or harness calls `advance` between the
/// engine's cycles instead. The engine carries out only what somebody still waits
/// for, so both renew the request, and take it back when they stop waiting.
public actor DeviceRequest {
    public enum Kind: Sendable, Equatable {
        /// Another device.
        case retire(DeviceID)
        /// This device, once everything is sent. If it is forced, what isn't sent stays
        /// only here.
        case retireThis(isForced: Bool)
        case rejoin
    }

    /// What only this device may have after its retirement.
    public struct Left: Sendable, Equatable {
        /// How many changes only this device has.
        public var unsent = 0
        /// How many changes that this device holds the bucket is known to lack, although they
        /// were sent.
        public var missing = 0
        /// How many files are here again that the bucket lacked.
        public var files = 0
        /// Whether a repair hasn't ended.
        public var isRepairing = false
        /// Whether the log has lost changes, of which nothing says whether they were sent.
        public var hasLost = false
        /// How it is known that the bucket has the rest.
        public var check = Check.listed
        /// Why it couldn't be checked which changes aren't sent.
        public var marksError: String?
        /// Where it has sent everything else.
        public var remote: SyncRemote?
    }

    public enum Check: Sendable {
        /// This request was written after a complete listing.
        case listed
        /// It isn't, since the retirement was forced.
        case forced
        /// It isn't, since something else retired the device before that.
        case byAnother
        /// The device was still joining. It takes no edits then, so there is no rest.
        case joining
    }

    public enum Outcome: Sendable, Equatable {
        case retired(label: String)
        case retiredThis(Left)
        case rejoined(as: DeviceID)

        /// - Parameter directory: that of the graph.
        public func text(of directory: URL) -> String {
            switch self {
            case .retired(let label):
                return "The device \(label) is retired. It stops syncing when it next connects"
            case .retiredThis(let left) where left.check == .joining:
                return "This device is retired, and no longer syncs. It was still joining, so it had "
                    + "nothing to send"
            case .retiredThis(let left):
                let missing = left.missing
                let word = shellQuoted(directory.path)
                let rejoin = shellCommand("ge sync rejoin", word)
                let repair = shellCommand("ge sync repair", word)
                let unsent = DeviceRequest.unsent(left.unsent, left.files)
                let isWhole = unsent == nil && missing == 0 && !left.isRepairing
                    && left.marksError == nil && !left.hasLost
                return [
                    "This device is retired, and no longer syncs",
                    left.check == .byAnother
                        ? "Another device or another program retired it before this request did, so it "
                            + "isn't known whether the bucket lacks anything that this device holds"
                        : nil,
                    unsent.map {
                        "\($0) not sent, and lost if this device is erased before it "
                            + "rejoins"
                    },
                    left.marksError,
                    left.hasLost
                        ? "Damage took changes out of this device's log, and it isn't known whether "
                            + "they were sent (log-incomplete)" : nil,
                    missing > 0
                        ? "The bucket lacks \(missing == 1 ? "1 change" : "\(missing) changes") that "
                            + "this device holds, maybe as the only one. A rejoin alone doesn't send "
                            + "that: before this device is erased, run \(rejoin), and then \(repair)"
                        : nil,
                    left.isRepairing
                        ? "The repair of the bucket hasn't ended, and goes on after a rejoin. Until "
                            + "then, the bucket can lack changes and files that only this device "
                            + "has, and they are lost if it is erased" : nil,
                    // It can't know whether the others have moved.
                    left.remote.map {
                        (left.check == .listed
                            ? "Everything" : "As far as this device knows, everything")
                            + " \(isWhole ? "" : "else ")was sent to \($0)"
                            + (left.check == .forced ? "; --force didn't check that" : "")
                            + ". If the graph has moved to another bucket, let this device "
                            + "rejoin and move there before it is erased"
                    },
                ].compactMap(\.self).joined(separator: ". ")
            case .rejoined(let device):
                return "This device syncs as a new one now, with the id \(device.hex)"
            }
        }
    }

    /// What it waits for, to be shown.
    public struct Waiting: Sendable, Equatable, CustomStringConvertible {
        /// How many changes aren't sent.
        public var unsent = 0
        /// How many files are here again that the bucket lacked. Counted once all changes
        /// are sent.
        public var files = 0
        public var isFirstSyncPending = false
        public var isRepairing = false
        /// Whether everything is sent, and the listing that confirms it hasn't ended.
        public var isListing = false
        /// Whether the engine has been asked to retire this device, or to do what else
        /// was wanted. Before that, a stop of this program leaves nothing.
        public var hasAsked = false
        public var isForced = false
        /// What went wrong. The engine goes on trying.
        public var problem: String?
        /// What waits for Wi-Fi, if `problem` is that.
        public var held: EngineActivity.Held?
        /// Whether only Wi-Fi or the user's permission gets this further.
        var needsWiFi: Bool {
            guard let held else { return false }
            return unsent == held.changes && files <= held.files && (!isRepairing || held.isRestOfRepair)
        }

        public var description: String { text(offersForce: true) }

        /// - Parameter offersForce: whether to say what wouldn't wait.
        package func text(offersForce: Bool) -> String {
            let text = if hasAsked {
                "Waiting for the sync service"
            } else if isFirstSyncPending {
                "Waiting until it is known that the graph's place in the bucket is free"
            } else if isRepairing {
                isForced
                    ? "Waiting until the repair of the bucket knows what is missing there"
                    : "Waiting for the repair of the bucket to end, which can take long"
                        + (offersForce
                            ? ". --force doesn't wait for that, and what the repair hasn't sent stays only here"
                            : "")
            } else if isListing {
                "Waiting for a listing of the whole bucket, which shows whether it lacks anything "
                    + "that this device holds" + (offersForce ? ". --force doesn't wait for that" : "")
            } else {
                "\(DeviceRequest.unsent(unsent, files) ?? "0 changes are") still to be sent"
            }
            return text + (problem.map { ": \($0)" } ?? "")
        }
    }

    public enum Progress: Sendable, Equatable {
        case waiting(Waiting)
        case ended(Outcome)
    }

    private let kind: Kind
    private let store: LogStore
    private let entry: any GraphEntry
    /// The graph when this began.
    private let source: SyncState
    private var hasAsked = false
    private var awaitsListing = false
    private var marksError: String?

    private init(
        _ kind: Kind, _ store: LogStore, _ entry: any GraphEntry, _ source: SyncState
    ) {
        (self.kind, self.store, self.entry, self.source) = (kind, store, entry, source)
    }

    /// The beginning of a sentence, or nil without any.
    package static func unsent(_ changes: Int, _ files: Int) -> String? {
        let parts = [(changes, "change"), (files, "file")].filter { $0.0 > 0 }
        if parts.isEmpty { return nil }
        return parts.map { "\($0) \($1)\($0 == 1 ? "" : "s")" }.joined(separator: " and ")
            + (changes + files == 1 ? " is" : " are")
    }

    /// Asks the engine, or throws why that can't be done now.
    public static func begin(
        _ kind: Kind, _ store: LogStore, entry: any GraphEntry
    ) async throws -> DeviceRequest {
        let request = DeviceRequest(kind, store, entry, try await store.syncState())
        try await request.checkNotPaused()
        if let entry = try await entry.read() {
            // The step to the new place forgets the other devices, and any request.
            try entry.checkNothingWaits(store.directory)
            // No engine would do it.
            if let change = RemoteHasChanged(
                store.directory, request.source, configured: entry.place) { throw change }
        }
        if case .retireThis(let isForced) = kind {
            try await request.mendUnsentMarks(isForced: isForced)
            if !isForced {
                // A forced one that was interrupted wouldn't wait for the changes.
                try await store.endRetirement(of: request.source.device, error: nil)
            }
        }
        try await request.ask()
        return request
    }

    /// Whoever erases the device then goes by what is said to be sent. A forced retirement has to
    /// work without that too.
    private func mendUnsentMarks(isForced: Bool) async throws {
        do {
            try await store.mendUnsentMarks()
        } catch let error as LogStoreError where isForced {
            marksError = error.description
        }
    }

    private func ask() async throws {
        switch kind {
        case .retire(let device):
            try await store.requestRetirement(of: device)
            hasAsked = true
        case .retireThis(let isForced):
            let now = try await store.requestOwnRetirement(
                of: source.device, isForced: isForced, awaitsListing: awaitsListing)
            (hasAsked, awaitsListing) = (now == .isAsked, now == .awaitsListing)
        case .rejoin:
            try await store.requestRejoin(of: source.device)
            hasAsked = true
        }
    }

    private func checkNotPaused() async throws {
        try await entry.read()?.checkNotStopped(store.directory)
    }

    /// Says that somebody still waits, and looks at what the engine has done. Throws if
    /// it failed, or if the graph was paused before the engine got to it.
    public func advance() async throws -> Progress {
        try await renew()
        return try await look()
    }

    private func renew() async throws {
        guard hasAsked else { return }
        try await store.renewRequest(of: device)
    }

    /// The device to retire, or nil for a rejoin.
    private var device: DeviceID? {
        switch kind {
        case .retire(let device): device
        case .retireThis: source.device
        case .rejoin: nil
        }
    }

    private func look() async throws -> Progress {
        let state = try await store.syncState()
        if let outcome = try await outcome(state) { return .ended(outcome) }
        do {
            try await checkNotPaused()
        } catch {
            if let outcome = try await takeBack() { return .ended(outcome) }
            throw error
        }
        if hasAsked {
            try await checkRequest(state)
        } else {
            // Then nothing is asked that the engine could refuse.
            if state.isFirstSyncPending, let error = state.lastError,
                error.contains(GraphAlreadyExists.code)
            {
                throw DeviceRequestError.failed(error)
            }
            try await ask()
        }
        return .waiting(try await waiting(state))
    }

    /// Throws if the graph isn't the one any more that was asked for.
    private func outcome(_ state: SyncState) async throws -> Outcome? {
        guard (state.graph, state.remote) == (source.graph, source.remote),
            // After a rejoin, it would retire the new id.
            device != source.device || state.device == source.device
        else { throw LogStoreError.lookAgain }
        switch kind {
        case .retire(let device):
            guard let now = try await store.retirement(of: device), now.isRetired,
                !now.isRequested, now.error == nil
            else { return nil }
            return .retired(label: try await store.label(of: device))
        case .retireThis(let isForced):
            guard state.isRetired else { return nil }
            let here = try await store.onlyHere()
            return .retiredThis(Left(
                unsent: here.unsent, missing: here.missing, files: here.files,
                isRepairing: here.isRepairing, hasLost: here.hasLost,
                check: state.maintenance == .joining ? .joining
                    : !hasAsked ? .byAnother : isForced ? .forced : .listed,
                marksError: marksError, remote: state.remote))
        case .rejoin:
            return state.device == source.device ? nil : .rejoined(as: state.device)
        }
    }

    /// Throws if the request has ended without success.
    private func checkRequest(_ state: SyncState) async throws {
        if case .rejoin = kind {
            if state.isRejoinRequested { return }
            guard let error = state.lastError,
                [GraphAlreadyExists.code, "(upgrade-needed)"].contains(where: error.contains)
            else { throw DeviceRequestError.dropped }
            throw DeviceRequestError.failed(error)
        }
        let now = try await store.retirement(of: device!)
        if now?.isRequested == true { return }
        // Also if the device had been retired before: the engine looked, and it isn't now.
        if let error = now?.error { throw DeviceRequestError.failed(error) }
        // It ended since `state` was read. The next look sees how.
        if now?.isRetired == true { return }
        try await checkNotRetiring(state)
        throw DeviceRequestError.dropped
    }

    /// Throws if the engine may be writing that the device is retired, or has done so
    /// and doesn't know yet.
    private func checkNotRetiring(_ state: SyncState) async throws {
        guard let device, state.retiring == device else { return }
        let label = try await store.label(of: device)
        throw DeviceRequestError.failed(
            RetirementUnconfirmed.description(
                of: device == state.device ? "this device" : "the device \(label)"))
    }

    private func waiting(_ state: SyncState) async throws -> Waiting {
        var waiting = Waiting(
            unsent: try await store.unsentCount(through: .max),
            isFirstSyncPending: state.isFirstSyncPending, isRepairing: state.repair != nil,
            isListing: awaitsListing, hasAsked: hasAsked, problem: state.lastError)
        if case .retireThis(let isForced) = kind { waiting.isForced = isForced }
        // That it is retired is no problem of a rejoin.
        if kind == .rejoin, state.isRetired { waiting.problem = nil }
        if !hasAsked, !waiting.isForced, waiting.problem == nil {
            // Such a change can stay unsent for good.
            waiting.problem = try await store.notices()
                .first { $0.hasPrefix(NoticeKind.uploadBlocked.rawValue) }
            if waiting.unsent == 0, state.repair == nil {
                let files = try await store.returnedFiles()
                waiting.files = files.count
                for file in files where waiting.problem == nil {
                    do { _ = try store.blobs.isIntact(file) } catch { waiting.problem = describe(error) }
                }
            }
            if case .retireThis = kind, waiting.problem == nil {
                // While the user lets them go, the engine may only not have written yet that none waits.
                waiting.held = try await store.sendingAnywhere() == nil ? store.activity().held : nil
                waiting.problem = waiting.held.map { _ in EngineActivity.Held.advice(store.directory) }
            }
        }
        return waiting
    }

    /// Takes the request back, since nobody waits for it any longer.
    /// - Parameter reason: a sentence with a code.
    /// - Parameter held: see `Waiting`.
    /// - Returns: what the engine has done by then. Otherwise this throws.
    public func giveUp(
        _ reason: String, held: EngineActivity.Held? = nil
    ) async throws -> Outcome {
        if let outcome = try await takeBack() { return outcome }
        if case .retireThis = kind, !hasAsked {
            throw DeviceRequestError.notSent(
                unsent: try await store.unsentCount(through: .max),
                files: try await store.returnedFiles().count,
                isRepairing: try await store.syncState().repair != nil, isListing: awaitsListing,
                reason: reason, held: held)
        }
        throw DeviceRequestError.gaveUp(reason: reason)
    }

    /// - Returns: what the engine has done by then. Throws if it is writing now.
    private func takeBack() async throws -> Outcome? {
        guard hasAsked else { return nil }
        try await store.takeBackRequest(of: device, from: source)
        let state = try await store.syncState()
        if let outcome = try await outcome(state) { return outcome }
        try await checkNotRetiring(state)
        return nil
    }

    /// Waits until it is done, no engine runs, or nothing has changed for too long while
    /// there is a problem. To be called once.
    /// - Parameter patience: as for `LastLook.run`.
    /// - Parameter renewal: how often it says that it still waits. The engine takes no
    ///   request that is older than a minute.
    /// - Parameter waitsForWiFi: false to give up at once when nothing else is missing.
    /// - Parameter onWait: called when what it waits for changes.
    /// - Parameter sleep: as for `LogStore.waitForEngine`.
    public func run(
        patience: Duration = .seconds(100), renewal: Duration = .seconds(10), waitsForWiFi: Bool = true,
        onWait: @Sendable (Waiting) -> Void = { _ in },
        sleep: @escaping @Sendable (Duration) async throws -> Void = { try await Task.sleep(for: $0) }
    ) async throws -> Outcome {
        let renewing = Task {
            while true {
                try await Task.sleep(for: renewal)
                // If it fails now, there is time to try again.
                try? await renew()
            }
        }
        defer { renewing.cancel() }
        var last: Waiting?
        let wait: EngineWait<Outcome>
        do {
            wait = try await LogStore.waitForEngine(of: store, patience: patience, sleep: sleep) {
                switch try await look() {
                case .ended(let outcome): return (.ended(outcome), last)
                case .waiting(let now):
                    if now != last { onWait(now) }
                    last = now
                    if !waitsForWiFi, now.needsWiFi {
                        return (.ended(try await giveUp(now.problem ?? "", held: now.held)), last)
                    }
                    return (.waiting(problem: now.problem), last)
                }
            }
        } catch {
            // In a task of its own, since this one may be cancelled.
            if let outcome = try await Task(operation: { try await takeBack() }).value {
                return outcome
            }
            throw error
        }
        switch wait {
        case .ended(let outcome): return outcome
        case .tooLong(let problem): return try await giveUp(problem, held: last?.held)
        case .noEngine:
            return try await giveUp(
                "The sync service isn't running. "
                    + "\(shellCommand("ge sync status", shellQuoted(store.directory.path))) says more "
                    + "(sync-service-not-running)")
        }
    }
}

/// Why a device wasn't retired or didn't rejoin.
public enum DeviceRequestError: Error, Equatable, CustomStringConvertible, LocalizedError {
    /// What the engine said.
    case failed(String)
    /// The request is gone, and wasn't carried out.
    case dropped
    /// This device isn't retired, since something is still to be sent, or nothing has confirmed
    /// that everything is.
    /// - Parameter held: what waits for Wi-Fi, if that is the reason.
    case notSent(
        unsent: Int, files: Int, isRepairing: Bool, isListing: Bool, reason: String,
        held: EngineActivity.Held? = nil)
    /// The request was taken back.
    case gaveUp(reason: String)

    public var description: String {
        switch self {
        case .failed(let text): return text
        case .dropped:
            return "The sync service didn't carry this out, since another program took the request "
                + "back or this computer slept meanwhile. Try again (request-dropped)"
        case .notSent(let unsent, let files, let isRepairing, let isListing, let reason, _):
            let what = [
                DeviceRequest.unsent(unsent, files).map { "\($0) not uploaded yet" },
                isRepairing ? "the repair of the bucket hasn't ended" : nil,
                isListing
                    ? "it isn't known whether the bucket lacks anything that this device holds" : nil,
            ].compactMap(\.self).joined(separator: ", and ")
            return "This device wasn't retired\(what.isEmpty ? "" : ", since \(what)"): \(reason). "
                + "With --force it is retired without that, and what isn't sent stays only here "
                + "(changes-not-sent)"
        case .gaveUp(let reason):
            return "No answer came, so the request was taken back, and nothing was done: \(reason)"
        }
    }

    public var errorDescription: String? { description }
}
