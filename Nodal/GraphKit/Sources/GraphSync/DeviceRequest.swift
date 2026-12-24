import Foundation
import GraphLogStore
import GraphStore

/// Retires a device, or lets this one rejoin, for a program that waits for it
/// (docs/storage-sync-next/retiring-pausing-and-rejoining.md). The graph's engine
/// does the work, in whatever process it runs, and is asked through the database.
///
/// `run` waits for the engine. A test or harness calls `advance` between the
/// engine's cycles instead.
public actor DeviceRequest {
    public enum Kind: Sendable, Equatable {
        /// Another device.
        case retire(DeviceID)
        /// This device, once everything is sent. If it is forced, what isn't sent stays
        /// only here.
        case retireThis(isForced: Bool)
        case rejoin
    }

    public enum Outcome: Sendable, Equatable, CustomStringConvertible {
        case retired(label: String)
        /// - Parameter unsent: how many changes only this device has.
        case retiredThis(unsent: Int)
        case rejoined(as: DeviceID)

        public var description: String {
            switch self {
            case .retired(let label):
                return "The device \(label) is retired. It stops syncing when it next connects"
            case .retiredThis(let unsent):
                let warning = unsent == 0
                    ? "" : ". \(DeviceRequest.changes(unsent)) not sent, and lost if this device is "
                        + "erased before it rejoins"
                return "This device is retired, and no longer syncs\(warning)"
            case .rejoined(let device):
                return "This device syncs as a new one now, with the id \(device.hex)"
            }
        }
    }

    /// What it waits for, to be shown.
    public struct Waiting: Sendable, Equatable, CustomStringConvertible {
        /// How many changes aren't sent.
        public var unsent = 0
        public var isFirstSyncPending = false
        public var isRepairing = false
        /// Whether the engine has been asked to retire this device, or to do what else
        /// was wanted. Before that, a stop of this program leaves nothing.
        public var hasAsked = false
        public var isForced = false
        /// What went wrong. The engine goes on trying.
        public var problem: String?

        public var description: String {
            let text = if hasAsked {
                "Waiting for the sync service"
            } else if isFirstSyncPending {
                "Waiting until it is known that the graph's place in the bucket is free"
            } else if isRepairing {
                isForced
                    ? "Waiting until the repair of the bucket knows what is missing there"
                    : "Waiting for the repair of the bucket to end, which can take long. --force "
                        + "doesn't wait for that, and what the repair hasn't sent stays only here"
            } else {
                "\(DeviceRequest.changes(unsent)) still to be sent"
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

    private init(
        _ kind: Kind, _ store: LogStore, _ entry: any GraphEntry, _ source: SyncState
    ) {
        (self.kind, self.store, self.entry, self.source) = (kind, store, entry, source)
    }

    static func changes(_ number: Int) -> String {
        number == 1 ? "1 change is" : "\(number) changes are"
    }

    /// Asks the engine, or throws why that can't be done now.
    public static func begin(
        _ kind: Kind, _ store: LogStore, entry: any GraphEntry
    ) async throws -> DeviceRequest {
        let request = DeviceRequest(kind, store, entry, try await store.syncState())
        try await request.checkNotPaused()
        // The engine would first forget what the database says of the other devices.
        if request.source.isMovePending(to: try await entry.read()?.remote.remote) {
            throw LogStoreError.movePending(store.directory)
        }
        if case .retireThis(isForced: false) = kind {
            // A forced one that was interrupted wouldn't wait for the changes.
            try await store.endRetirement(of: request.source.device, error: nil)
        }
        try await request.ask()
        return request
    }

    private func ask() async throws {
        switch kind {
        case .retire(let device):
            try await store.requestRetirement(of: device)
            hasAsked = true
        case .retireThis(let isForced):
            hasAsked = try await store.requestOwnRetirement(isForced: isForced)
        case .rejoin:
            try await store.requestRejoin()
            hasAsked = true
        }
    }

    private func checkNotPaused() async throws {
        if try await entry.read()?.isPaused == true { throw RecoveryError.paused(store.directory) }
    }

    /// Looks at what the engine has done. Throws if it failed, or if the graph was paused
    /// before the engine got to it.
    public func advance() async throws -> Progress {
        let state = try await store.syncState()
        guard (state.graph, state.remote) == (source.graph, source.remote) else {
            throw LogStoreError.lookAgain
        }
        if let outcome = try await outcome(state) { return .ended(outcome) }
        try await checkNotPaused()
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

    private func outcome(_ state: SyncState) async throws -> Outcome? {
        switch kind {
        case .retire(let device):
            guard let now = try await store.retirement(of: device), now.isRetired,
                !now.isRequested, now.error == nil
            else { return nil }
            return .retired(label: try await store.label(of: device))
        case .retireThis:
            return state.isRetired
                ? .retiredThis(unsent: try await store.unsentChanges().count) : nil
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
            else { throw DeviceRequestError.dropped(store.directory) }
            throw DeviceRequestError.failed(error)
        }
        var device = state.device
        if case .retire(let other) = kind { device = other }
        let now = try await store.retirement(of: device)
        if now?.isRequested == true { return }
        // It ended since `state` was read. The next look sees how.
        if now?.isRetired == true { return }
        if let error = now?.error { throw DeviceRequestError.failed(error) }
        throw DeviceRequestError.dropped(store.directory)
    }

    private func waiting(_ state: SyncState) async throws -> Waiting {
        var waiting = Waiting(
            unsent: try await store.unsentChanges().count,
            isFirstSyncPending: state.isFirstSyncPending, isRepairing: state.repair != nil,
            hasAsked: hasAsked, problem: state.lastError)
        if case .retireThis(let isForced) = kind { waiting.isForced = isForced }
        if !hasAsked, !waiting.isForced, waiting.problem == nil {
            // Such a change can stay unsent for good.
            waiting.problem = try await store.notices()
                .first { $0.hasPrefix(NoticeKind.uploadBlocked.rawValue) }
        }
        return waiting
    }

    /// Takes the request back, since nobody waits for it any longer.
    /// - Parameter reason: a sentence with a code.
    /// - Returns: what the engine has done by then. Otherwise this throws.
    public func giveUp(_ reason: String) async throws -> Outcome {
        switch kind {
        case .retire(let device): try await store.endRetirement(of: device, error: nil)
        case .retireThis: try await store.endRetirement(of: source.device, error: nil)
        case .rejoin: try await store.dropRejoinRequest()
        }
        let state = try await store.syncState()
        if let outcome = try await outcome(state) { return outcome }
        if case .retireThis = kind, !hasAsked {
            throw DeviceRequestError.notSent(
                unsent: try await store.unsentChanges().count, isRepairing: state.repair != nil,
                reason: reason)
        }
        throw DeviceRequestError.gaveUp(reason: reason)
    }

    /// Waits until it is done, no engine runs, or nothing has changed for too long while
    /// there is a problem. To be called once.
    /// - Parameter patience: as for `LastLook.run`.
    /// - Parameter onWait: called when what it waits for changes.
    public func run(
        patience: Duration = .seconds(100), onWait: @Sendable (Waiting) -> Void = { _ in }
    ) async throws -> Outcome {
        var last: Waiting?
        let wait: EngineWait<Outcome> = try await LogStore.waitForEngine(
            of: store, patience: patience
        ) {
            switch try await advance() {
            case .ended(let outcome): return .ended(outcome)
            case .waiting(let now):
                if now != last { onWait(now) }
                last = now
                return .waiting(problem: now.problem)
            }
        }
        switch wait {
        case .ended(let outcome): return outcome
        case .tooLong(let problem): return try await giveUp(problem)
        case .noEngine:
            // A pause stops the engine too.
            if case .ended(let outcome) = try await advance() { return outcome }
            return try await giveUp("The sync service isn't running (sync-service-not-running)")
        }
    }
}

/// Why a device wasn't retired or didn't rejoin.
public enum DeviceRequestError: Error, Equatable, CustomStringConvertible, LocalizedError {
    /// What the engine said.
    case failed(String)
    /// The graph was paused and resumed meanwhile, and the request went.
    case dropped(URL)
    /// This device isn't retired, since something is still to be sent.
    case notSent(unsent: Int, isRepairing: Bool, reason: String)
    /// The request was taken back. The engine may have been carrying it out.
    case gaveUp(reason: String)

    public var description: String {
        switch self {
        case .failed(let text): return text
        case .dropped(let directory):
            return "Syncing \(directory.path) was paused before this was carried out, so it was "
                + "dropped. Once ge sync resume '\(directory.path)' has resumed it, try again "
                + "(graph-paused)"
        case .notSent(let unsent, let isRepairing, let reason):
            let what = [
                unsent > 0 ? "\(DeviceRequest.changes(unsent)) not uploaded yet" : nil,
                isRepairing ? "the repair of the bucket hasn't ended" : nil,
            ].compactMap(\.self).joined(separator: ", and ")
            return "This device wasn't retired\(what.isEmpty ? "" : ", since \(what)"): \(reason). "
                + "With --force it is retired without that, and what isn't sent stays only here "
                + "(changes-not-sent)"
        case .gaveUp(let reason):
            return "No answer came, and the request was taken back, unless the sync service was just "
                + "carrying it out. ge sync status shows the devices: \(reason)"
        }
    }

    public var errorDescription: String? { description }
}
