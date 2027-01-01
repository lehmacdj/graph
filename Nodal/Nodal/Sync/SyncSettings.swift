//
//  SyncSettings.swift
//  Nodal
//
//  Created by Devin Lehmacher on 12/27/26.
//

import Foundation
import GraphLogStore
import GraphStore
import GraphSync
import Synchronization
import SyncService

/// The sync settings of an open graph (docs/storage-sync/commands-and-configuration.md, Settings
/// in the app). They hold what is stored, and every change is a ``SyncAction``.
@MainActor
@Observable
final class SyncSettings: Identifiable {
    /// What the screen shows, as it was read last.
    struct Details: Sendable {
        var state: SyncState
        var status: SyncStatus
        /// Of the sync configuration.
        var entry: GraphConfiguration?
        /// The bucket that the configuration names, or the one that the graph remembers.
        var remote: RemoteOptions?
        var keepsAllFiles: Bool
        /// Whose credentials are stored for the bucket, without the secret.
        var accessKeyID: String?
        /// Why that can't be read.
        var credentialsProblem: String?

        var isSynced: Bool { state.mode == .synced }
        /// Whether "Resume" has something to do.
        var isStopped: Bool { entry?.graph.isStopped == true }
        var isKeyNeeded = false
    }

    private(set) var store: LogStore
    let context: ServiceContext
    private(set) var status: GraphSyncStatus
    private(set) var details: Loading<Details> = .loading
    /// Why the graph isn't open, for the user. How it syncs can often be read all the same.
    var openingProblem: String?
    /// The one that is shown.
    var action: SyncAction?
    /// Whether the bucket is being asked if it accepts credentials, and why they weren't stored.
    private(set) var isSaving = false
    private(set) var savingProblem: String?

    /// The one that the graph couldn't be merged into since this device lacks its key, so that the code is
    /// asked for.
    private(set) var targetWithoutKey: FoundGraph?

    /// Called when the graph has become another one, so that it has to be opened again.
    @ObservationIgnored private let onNewGraph: @MainActor (URL) -> Void
    /// Called with what came of it when the graph was removed from this device.
    @ObservationIgnored private let onRemoved: @MainActor (URL, String) -> Void
    @ObservationIgnored private let startService: @MainActor () async -> String?
    @ObservationIgnored private var loading: Task<Void, Never>?
    @ObservationIgnored private var mustLoadAgain = false
    @ObservationIgnored private(set) var saving: Task<Void, Never>?
    /// Of the large files that go up or come down now, by hash, if they have one.
    private(set) var fileNames: [String: String] = [:]
    /// While the user waits for a look into the bucket.
    private var look: Task<Void, Never>?
    var isLooking: Bool { look != nil }
    /// Why the last one that the user asked for couldn't be done.
    private(set) var lookProblem: String?
    @ObservationIgnored private var lastReturn: ContinuousClock.Instant?
    /// Why the large files that wait for Wi-Fi couldn't be let go.
    private(set) var sendingProblem: String?

    init(
        store: LogStore, context: ServiceContext = .app,
        onNewGraph: @escaping @MainActor (URL) -> Void = { GraphSessions.shared.reopen($0) },
        startService: @escaping @MainActor () async -> String? = SyncServiceStart.turnOn,
        onRemoved: @escaping @MainActor (URL, String) -> Void = { GraphSessions.shared.remove($0, saying: $1) }
    ) {
        self.store = store
        self.context = context
        self.onNewGraph = onNewGraph
        self.onRemoved = onRemoved
        self.startService = startService
        status = Self.status(of: store, context, onNewGraph)
    }

    private static func status(
        of store: LogStore, _ context: ServiceContext, _ onNewGraph: @escaping @MainActor (URL) -> Void
    ) -> GraphSyncStatus {
        GraphSyncStatus(store: store, context: context) { onNewGraph(store.directory) }
    }

    /// Goes on with the graph as it was opened again.
    func use(_ store: LogStore) {
        if store === self.store { return }
        stopLooking()
        self.store = store
        let isInBackground = status.isInBackground
        status = Self.status(of: store, context, onNewGraph)
        status.isInBackground = isInBackground
        load()
    }

    var name: String { store.directory.lastPathComponent }

    /// Makes a text that names commands of `ge` one for this screen.
    var adapted: @Sendable (String) -> String {
        { [directory = store.directory] in SyncAdvice.app.adapted($0, of: directory) }
    }

    var problems: [SyncProblem] {
        guard var state = status.state else { return [] }
        // what was read from the whole log knows more
        if details.loaded?.status.hasLost == true { state.hasLostChanges = true }
        return state.problems(of: store.directory, advice: .app)
    }

    /// Whether to rejoin helps: a retired device, and one whose problem is that it needs a new id.
    var offersRejoining: Bool {
        details.loaded?.state.isRetired == true
            || problems.contains { $0.text.contains("“Rejoin as a new device”") }
    }

    // MARK: Reading

    /// Reads everything again. What comes while it reads makes it read once more.
    @discardableResult
    func load() -> Task<Void, Never> {
        if let loading {
            mustLoadAgain = true
            return loading
        }
        let task = Task {
            repeat {
                mustLoadAgain = false
                do {
                    details = .loaded(try await Self.read(store, context))
                } catch {
                    details = .failed(error)
                }
            } while mustLoadAgain
            loading = nil
        }
        loading = task
        return task
    }

    @concurrent private nonisolated static func read(
        _ store: LogStore, _ context: ServiceContext
    ) async throws -> Details {
        let path = store.directory.path
        let configuration = try context.configuration.load()
        let entry = configuration.graph(directory: path)
        let state = try await store.syncState()
        // it reads the whole log, and edits would wait for the store of the app
        let status = try await LogStore(at: store.directory, options: .app, readOnly: true).syncStatus()
        var details = Details(
            state: state, status: status, entry: entry,
            remote: entry?.remote ?? state.remote.map { configuration.remote($0) },
            keepsAllFiles: try await store.keepsAllFiles())
        details.isKeyNeeded = try await store.notices()
            .contains { $0.hasPrefix(NoticeKind.keyNeeded.rawValue) }
        // the notice stays until the engine has reached the bucket with a key that came since
        if details.isKeyNeeded, let id = details.state.key,
            let keys = try? await context.keys.items(of: details.state.graph) {
            details.isKeyNeeded = keys[id] == nil
        }
        if let remote = details.remote, remote.needsCredentials {
            do {
                details.accessKeyID = try context.accessKeyID(for: remote)
            } catch {
                details.credentialsProblem = describe(error)
            }
        }
        return details
    }

    /// By hash, those of which ``fileNames`` has the names.
    var largeFiles: [String] {
        guard let activity = status.state?.activity else { return [] }
        return [activity.sending, activity.receiving].compactMap(\.self).flatMap(\.large).map(\.hash)
    }

    func nameFiles() async {
        let store = store
        var names: [String: String] = [:]
        for hash in largeFiles { names[hash] = try? await store.nameOfFile(hash) }
        if !Task.isCancelled { fileNames = names }
    }

    // MARK: Looking into the bucket

    /// Whoever switches between apps comes back again and again.
    static let quietAfterLook = Duration.seconds(30)

    /// Looks what is new, since the user comes to the graph. Nothing is said if that isn't possible.
    @discardableResult
    func lookOnReturn() -> Task<Void, Never>? {
        // a look that failed leaves no time in the database
        if let lastReturn, .now - lastReturn < Self.quietAfterLook { return nil }
        return Task { [store] in
            do {
                // an engine that starts looks anyway
                guard try EngineLock.isHeld(graph: store.directory) else { return }
                if try await store.requestLookInPassing(unlessWithin: Self.quietAfterLook) {
                    lastReturn = .now
                }
            } catch {
                logWarn("can't ask for a look into the bucket: \(describe(error))")
            }
        }
    }

    @discardableResult
    func lookNow() -> Task<Void, Never>? {
        if isLooking { return nil }
        lookProblem = nil
        var context = context
        context.output = { _ in }
        context.errorOutput = { _ in }
        context.handlesSignals = false
        context.advice = .app
        let task = Task { [store, context] in
            var problem: String?
            do {
                try await GraphActions(store, context).look()
            } catch {
                problem = adapted(describe(error))
            }
            // after `stopLooking`, this can be another look
            if !Task.isCancelled { (look, lookProblem) = (nil, problem) }
        }
        look = task
        return task
    }

    /// Whoever asked has left, or the graph has become another one. The engine looks all the same.
    func stopLooking() {
        look?.cancel()
        (look, lookProblem) = (nil, nil)
    }

    /// The large files that wait for Wi-Fi go up over any connection.
    @discardableResult
    func sendLargeFiles() -> Task<Void, Never> {
        sendingProblem = nil
        return Task { [store] in
            do {
                try await store.sendAnywhere()
            } catch {
                sendingProblem = adapted(describe(error))
            }
        }
    }

    // MARK: Actions

    /// Shows an action, and begins with it unless something is explained first. Nothing happens while
    /// another one goes on.
    @discardableResult
    func begin(
        _ title: String, explanation: String? = nil, offersKeyCode: Bool = false,
        offersKeyCodeFirst: Bool = false, _ choices: SyncAction.Choice...
    ) -> SyncAction {
        if let action, !action.phase.isEnd { return action }
        let action = SyncAction(
            title, in: self, explanation: explanation, offersKeyCode: offersKeyCode,
            offersKeyCodeFirst: offersKeyCodeFirst, choices: choices)
        self.action = action
        if explanation == nil { action.start(choices[0]) }
        return action
    }

    /// Enables sync, or changes the bucket. Nothing changes if the bucket doesn't accept what was
    /// entered as its credentials.
    func configure(_ remote: RemoteOptions, _ entry: CredentialsEntry = .init()) {
        let begins = details.loaded?.entry == nil
        begin(
            begins ? "Enable sync" : "Change the storage",
            offersKeyCode: details.loaded?.isSynced == false,
            .init(
                label: "",
                work: {
                    try await $0.checkPrefix(of: remote)
                    try await $0.save(entry, for: remote)
                    try await $0.configure(remote)
                },
                next: begins ? startService : nil))
    }

    /// The credentials are as for `configure`.
    /// - Parameter code: the other graph's key code, or an empty text.
    func merge(
        into graph: GraphID, at remote: RemoteOptions, _ entry: CredentialsEntry = .init(), code: String = ""
    ) {
        begin(
            "Merge into another graph",
            .init(label: "") { [weak self] in
                try await $0.save(entry, for: remote)
                do {
                    try await $0.merge(into: graph, remote: remote, code: code.isEmpty ? nil : code)
                } catch let error as SyncSetupError {
                    if case .keyNotHere = error {
                        await self?.askForKey(of: FoundGraph(graph, at: remote))
                    }
                    throw error
                }
            })
    }

    private func askForKey(of target: FoundGraph) { targetWithoutKey = target }

    func dismissNotices() {
        begin("Dismiss notices", .init(label: "") { try await $0.dismissNotices() })
    }

    func pause() { begin("Pause", .init(label: "") { try await $0.pause() }) }
    func resume() { begin("Resume", .init(label: "") { try await $0.resume() }) }

    func keepAllFiles(_ isOn: Bool) {
        begin("Keep all files", .init(label: "") { try await $0.keepAllFiles(isOn) })
    }

    /// It asks by itself.
    func retire(_ device: SyncStatus.Device) {
        let id = device.record.device.hex
        begin("Retire a device", .init(label: "") { try await $0.retire(id) })
    }

    func retireThisDevice() {
        begin(
            "Retire this device",
            explanation: """
                This device stops syncing \(name) once everything is sent, and the other devices no \
                longer wait for it. The graph stays here, and what you change in it afterwards reaches \
                no other device. It can rejoin as a new device.

                Before that, this device compares its changes with the whole bucket. If the bucket lacks any \
                of them, repair it first.

                Without sending, nothing is compared, and what isn't sent and what the bucket lacks may \
                stay only here.
                """,
            .init(label: "Retire this device", isDestructive: true) { try await $0.retireThis(isForced: false) },
            .init(label: "Retire without sending", isDestructive: true) {
                try await $0.retireThis(isForced: true)
            })
    }

    func rejoin() {
        begin(
            "Rejoin as a new device",
            explanation: """
                This device syncs \(name) again under a new id. What was changed here and not sent yet \
                is sent then.
                """,
            .init(label: "Rejoin as a new device") { try await $0.rejoin() })
    }

    func repair() {
        begin(
            "Repair the bucket",
            explanation: """
                This device reads everything that the bucket holds of \(name), and sends again what the \
                bucket lacks and this device has. Nothing is deleted. It can take long and download much, \
                and it goes on if you stop waiting for it. Do the same on the other devices: each can only put back \
                what it holds.
                """,
            .init(label: "Repair the bucket") { try await $0.repair() })
    }

    func rebuild() {
        begin(
            "Rebuild this graph",
            explanation: """
                Computes everything that \(name) shows on this device again from its log of changes. \
                Nothing is lost, and nothing is sent. The graph can't be changed until it is done.
                """,
            .init(label: "Rebuild this graph") { try await $0.rebuild() })
    }

    /// Deletes the graph here, or moves it to the Trash, once the bucket has all of it. Otherwise it asks
    /// by itself, as it does for one that isn't synced.
    func removeFromThisDevice() {
        let details = details.loaded, text = Mutex("")
        let remove = SyncAction.Choice(label: "Remove from this device", isDestructive: true) {
            let said = try await $0.remove()
            text.withLock { $0 = said }
        } next: { [adapted, onRemoved, directory = store.directory] in
            onRemoved(directory, adapted(text.withLock { $0 }))
            return nil
        }
        guard let details, details.isSynced, !details.state.isFirstSyncPending else {
            begin("Remove from this device", remove)
            return
        }
        let bucket = details.remote.map { "\($0.remote)" } ?? "the bucket"
        let isLast = !details.status.devices.contains { !$0.isOwn && $0.record.retired == nil }
        let hasKey = details.state.key != nil && !details.isKeyNeeded
        let keepers = isLast ? "The bucket keeps" : "The bucket and your other devices keep"
        let goes = context.trash == nil
            ? "\(name) is deleted from this device" : "\(name) goes to the Trash, with all that is in its folder"
        var explanation = details.state.isRetired
            ? """
                This device is retired, so nothing more is sent to \(bucket). \(goes). \
                \(keepers) what was sent, and you can join the graph again.
                """
            : """
                Everything that isn't sent yet goes to \(bucket) first. Then \(goes). \
                \(keepers) it, and you can join it again. If the graph has moved to another bucket, \
                move this device there first.
                """
        if isLast {
            let then = context.trash == nil ? "After this" : "Once the Trash is emptied,"
            explanation += "\n\n" + """
                No other device syncs this graph. \(then) only the bucket has it, and only its key can read \
                it. 
                """ + (hasKey
                    ? "The key stays in the Keychain. Save its code first."
                    : "This device doesn't have the key. Make sure first that you have its code.")
        }
        begin(
            "Remove from this device", explanation: explanation, offersKeyCodeFirst: isLast && hasKey, remove)
    }

    /// Gets the graph's key from its code, for a device that lacks it.
    func enterKeyCode(_ code: String) {
        begin("Use the key code", .init(label: "") { try await $0.enterKeyCode(code) })
    }

    // MARK: Credentials

    /// Stores what was entered once the bucket has accepted it, since all of the user's devices get it.
    func save(_ entry: CredentialsEntry, for remote: RemoteOptions) {
        guard !isSaving else { return }
        (isSaving, savingProblem) = (true, nil)
        saving = Task {
            do {
                try await context.saveCredentials(
                    for: remote, accessKeyID: entry.accessKeyID(for: remote), secret: entry.secret)
                load()
            } catch {
                if !Task.isCancelled { savingProblem = describe(error) }
            }
            isSaving = false
        }
    }

    /// Forgets the credentials that the bucket hasn't accepted yet.
    func stopSaving() {
        saving?.cancel()
        savingProblem = nil
    }

    /// The access key id that is stored for a bucket, which can be another one than the graph's.
    func accessKeyID(for remote: RemoteOptions) throws -> String? {
        try context.accessKeyID(for: remote)
    }

    func keyCode() async throws -> String { try await GraphActions(store, context).keyCode() }
}

private extension GraphActions {
    /// Stores what was entered before an action, if anything was, once the bucket has accepted it.
    func save(_ entry: CredentialsEntry, for remote: RemoteOptions) async throws {
        if entry.isEmpty(for: remote) { return }
        try await saveCredentials(
            for: remote, accessKeyID: entry.accessKeyID(for: remote), secret: entry.secret)
    }
}
