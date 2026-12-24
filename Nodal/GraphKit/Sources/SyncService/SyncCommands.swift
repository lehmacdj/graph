import Foundation
import GraphLogStore
import GraphStore
import GraphSync
import Synchronization

/// The commands (docs/storage-sync-next/commands-and-configuration.md, `ge sync`). Each
/// writes what it did to the context's output, and throws if it couldn't.
struct SyncCommands {
    let context: ServiceContext

    func execute(_ command: Invocation.Command) async throws -> Int32 {
        switch command {
        case .help: say(Invocation.usage(context.programName))
        case .run: try await ServiceRunner(context: context).run()
        case .printPlist(let bundleProgram):
            let data = try LaunchAgent.plist(
                bundleProgram: bundleProgram ?? LaunchAgent.embeddedProgram,
                arguments: context.agentArguments)
            say(String(decoding: data, as: UTF8.self))
        case .setCredentials(let accessKeyID): try setCredentials(accessKeyID: accessKeyID)
        case .add(let directory, let remote): try await add(directory, remote: remote)
        case .join(_, _, _, merge: true, _): throw ServiceError.notBuilt("Merging graphs")
        case .join(let directory, let graph, let remote, merge: false, _):
            try await join(directory, graph: graph, remote: remote)
        case .status(let directory): return try await status(directory)
        case .dismiss(let directory): try await dismiss(directory)
        case .repair(let directory, let remote, let isAgreed):
            try await repair(directory, remote: remote, isAgreed: isAgreed)
        case .rebuild(let directory): try await rebuild(directory)
        case .pause(let directory): try await pause(directory)
        case .resume(let directory): try await resume(directory)
        case .retire: throw ServiceError.notBuilt("Retiring a device")
        case .rejoin: throw ServiceError.notBuilt("Rejoining")
        case .allFiles: throw ServiceError.notBuilt("Keeping all files on this device")
        }
        return 0
    }

    // MARK: What the commands share

    private func say(_ text: String) { context.output(text) }
    private func warn(_ text: String) { context.errorOutput("warning: \(text)") }

    private func path(_ directory: String) -> String {
        absolutePath(directory, relativeTo: context.workingDirectory)
    }

    /// The graph in a directory that must hold one.
    private func openGraph(_ directory: String) throws -> (path: String, store: LogStore) {
        let path = path(directory)
        try checkGraph(at: path)
        return (path, try LogStore(at: URL(filePath: path, directoryHint: .isDirectory)))
    }

    /// Asks a question that takes a yes to go on.
    private func confirm(_ text: String, isAgreed: Bool) throws {
        if isAgreed { return }
        guard context.isInteractive else {
            context.errorOutput(text)
            throw ServiceError.needsConfirmation
        }
        say(text)
        let answer = context.readLine("Go on without that? [y/N] ")
            .trimmingCharacters(in: .whitespaces).lowercased()
        guard ["y", "yes"].contains(answer) else { throw ServiceError.declined }
    }

    /// Runs what an interruption by the user only cuts short.
    /// - Parameter rest: a sentence about what goes on then.
    private func interruptible<T: Sendable>(
        _ rest: String, _ body: @escaping @Sendable () async throws -> T
    ) async throws -> T {
        let task = Task { try await body() }
        // The system lets go of a handler later, and the result can be a lock.
        let current = Mutex(Optional(task))
        let signals = SignalHandlers([SIGINT, SIGTERM]) { _ in current.withLock { $0?.cancel() } }
        defer {
            withExtendedLifetime(signals) {}
            current.withLock { $0 = nil }
        }
        do {
            return try await withTaskCancellationHandler {
                try await task.value
            } onCancel: {
                task.cancel()
            }
        } catch where task.isCancelled {
            throw ServiceError.interrupted(rest)
        }
    }

    /// Waits for the engine, and shows its progress and what is in its way.
    /// - Parameter work: what the engine does, for messages.
    /// - Parameter progress: what to show, or nil when the work is done.
    /// - Returns: false if no engine runs. Then this has said so.
    private func waitForEngine(
        of store: LogStore, _ work: String,
        progress: @escaping @Sendable (SyncState) async throws -> String?
    ) async throws -> Bool {
        let (context, name) = (context, shellQuoted(store.directory.path))
        let end = try await interruptible(
            "\(work) goes on when the sync service runs, and ge sync status \(name) shows how far "
                + "it is"
        ) { () -> EngineWait<Void> in
            var (shown, problem) = ("", String?.none)
            var last = ContinuousClock.now - .seconds(60)
            return try await LogStore.waitForEngine(of: store, patience: context.patience) {
                let state = try await store.syncState()
                guard let text = try await progress(state) else { return .ended(()) }
                if text != shown, ContinuousClock.now - last > .seconds(2) {
                    context.output(text)
                    (shown, last) = (text, .now)
                }
                if let error = state.lastError, error != problem {
                    context.errorOutput("warning: \(error)")
                }
                problem = state.lastError
                return .waiting(problem: problem)
            }
        }
        switch end {
        case .ended: return true
        case .tooLong(let problem): throw ServiceError.stoppedWaiting(problem: problem)
        case .noEngine:
            // The last look can have been before the engine's last words.
            if try await progress(try await store.syncState()) == nil { return true }
            say("The sync service doesn't sync \(store.directory.path) now. \(work) goes on when it "
                + "does. ge sync status \(name) says more (sync-service-not-running)")
            return false
        }
    }

    /// Waits until no engine syncs the graph.
    private func takeLock(_ store: LogStore) async throws -> EngineLock? {
        if let lock = try await EngineLock.tryAcquire(graph: store.directory) { return lock }
        say("Waiting for the sync service to stop syncing \(store.directory.path)…")
        return try await EngineLock.acquire(graph: store.directory, timeout: context.lockPatience)
    }

    // MARK: Credentials

    private func setCredentials(accessKeyID given: String?) throws {
        let store = try context.requireCredentials()
        if given == nil, !context.isInteractive { throw ServiceError.accessKeyIDNeeded }
        let id = (given ?? context.readLine("Access key id: "))
            .trimmingCharacters(in: .whitespacesAndNewlines)
        guard !id.isEmpty else { throw ServiceError.emptyAccessKeyID }
        let secret = context.readSecret("Secret access key: ")
            .trimmingCharacters(in: .whitespacesAndNewlines)
        guard !secret.isEmpty else { throw ServiceError.emptySecret }
        try store.save(S3Credentials(accessKeyID: id, secretAccessKey: secret))
        DarwinNotification.post(ConfigurationFile.changedNotification)
        say("Stored the credentials for \(id) in \(context.credentialsPlace)")
    }

    // MARK: Beginning to sync

    private func add(_ directory: String, remote given: RemoteOptions?) async throws {
        let (path, store) = try openGraph(directory)
        let entry = try context.configuration.load().graph(directory: path)
        guard let remote = given ?? entry?.remote else { throw ServiceError.needsRemote(path) }
        try remote.checkEndpoint()
        let credentials = remote.needsCredentials ? try context.requireCredentials() : nil
        let state = try await store.syncState()
        if state.isMergePending { throw LogStoreError.mergePending(store.directory) }
        // The engine sends nothing to another bucket by itself.
        let isElsewhere = state.mode == .synced && state.remote != remote.remote
            && state.repairRemote != remote.remote
        if state.mode == .local { try await switchToSynced(store, path, remote) }
        try context.configuration.change {
            // A pause is the user's, or belongs to a recovery that is running.
            let paused = $0.graph(directory: path)?.pausedSince
            $0.set(GraphConfiguration(
                directory: path, ConfiguredGraph(remote: remote, pausedSince: paused)))
        }
        if Self.isProtected(path) {
            warn("\(path) is in a folder that macOS protects from background programs, so the sync "
                + "service may get no access to it. Keep graphs elsewhere, such as in ~/Graphs "
                + "(protected-folder)")
        }
        if let credentials, try credentials.accessKeyID() == nil {
            if context.isInteractive {
                say("No object storage credentials are stored on this Mac yet.")
                try setCredentials(accessKeyID: nil)
            } else {
                warn(ServiceError.noCredentials.description)
            }
        }
        if isElsewhere {
            let old = state.remote.map { "syncs with \($0)" }
                ?? "doesn't say which bucket it syncs with"
            warn("The graph \(old), and is configured for \(remote.remote) now. Nothing is sent or "
                + "received until you run ge sync repair \(shellQuoted(path)). To move a graph, it is "
                + "better to leave its configuration as it is, and to run ge sync repair with the "
                + "new remote options, since that looks at the old bucket first (remote-changed)")
        } else {
            say("Syncing \(path) (graph \(state.graph.hex)) with \(remote.remote)")
        }
        if entry?.isPaused == true {
            warn("Syncing \(path) is paused. ge sync resume \(shellQuoted(path)) starts it again "
                + "(graph-paused)")
        }
        say("On another device: ge sync join <dir> \(state.graph.hex) \(remote.arguments)")
    }

    private func switchToSynced(
        _ store: LogStore, _ path: String, _ remote: RemoteOptions
    ) async throws {
        let setup = SyncSetup(remote: remote.remote, keys: try context.requireKeys())
        var bucket: (any ObjectStore)?
        var problem: String?
        do {
            bucket = try context.openBucket(remote)
        } catch ServiceError.noCredentials {
            // The caller says so.
        } catch {
            problem = describe(error)
        }
        guard case .switched(let couldNotLook) = try await setup.add(store, to: bucket) else {
            return  // another program was faster
        }
        say("Switched \(path) from local to synced")
        if let problem = couldNotLook ?? problem {
            warn("Couldn't look whether the bucket holds this graph already. The sync service looks "
                + "before it sends anything: \(problem)")
        }
        say("If every copy of the graph's key is lost, nobody can read the bucket any more. The "
            + "Nodal app can show the key as a code to save")
    }

    private static func isProtected(_ path: String) -> Bool {
        let home = URL.homeDirectory.path
        return ["Documents", "Desktop", "Downloads", "Library/Mobile Documents"].contains {
            "\(path)/".hasPrefix("\(home)/\($0)/")
        }
    }

    private func join(
        _ directory: String, graph: GraphID, remote given: RemoteOptions?
    ) async throws {
        let path = path(directory)
        let url = URL(filePath: path, directoryHint: .isDirectory)
        let entry = try context.configuration.load().graph(directory: path)
        guard let remote = given ?? entry?.remote else { throw ServiceError.needsRemote(path) }
        try remote.checkEndpoint()
        let setup = SyncSetup(remote: remote.remote, keys: try context.requireKeys())
        let isNew = try LogStore.isFree(url)
        let store = try await setup.join(graph, at: url, in: try context.openBucket(remote))
        try context.configuration.change {
            // An old entry can be of a graph that was here before.
            let paused = isNew ? nil : $0.graph(directory: path)?.pausedSince
            $0.set(GraphConfiguration(
                directory: path, ConfiguredGraph(remote: remote, pausedSince: paused)))
        }
        say("\(isNew ? "Created \(path) as" : "\(path) is") a new device of graph \(graph.hex), "
            + "which syncs with \(remote.remote)")
        let isDone = try await waitForEngine(of: store, "Reading the history") { state in
            state.maintenance == .joining ? try await store.historyProgress()?.description : nil
        }
        if isDone { say("Read the history. \(path) is complete") }
    }

    // MARK: Pausing

    private func pause(_ directory: String) async throws {
        let (path, store) = try openGraph(directory)
        let entry = context.configuration.entry(directory: path)
        if let date = try await entry.read()?.pausedSince {
            say("Syncing \(path) is paused already, since \(shownDate(date))")
        } else {
            try await GraphRecovery(store, entry: entry).pause()
        }
        // The user may be about to copy the directory.
        guard try await interruptible("The graph stays paused", { try await takeLock(store) }) != nil
        else { throw ServiceError.serviceBusy(path, isPaused: true) }
        say("Syncing \(path) is paused. What you change waits here until ge sync resume "
            + shellQuoted(path))
    }

    private func resume(_ directory: String) async throws {
        let (path, store) = try openGraph(directory)
        let entry = context.configuration.entry(directory: path)
        let isMergePending = try await store.pendingMerge() != nil
        let before = try await entry.read()
        guard before != nil || isMergePending else {
            throw RecoveryError.notConfigured(store.directory)
        }
        try await GraphRecovery(store, entry: entry).resume()
        say(before?.isPaused == true || isMergePending
            ? "Resumed syncing \(path)" : "Syncing \(path) isn't paused")
    }

    // MARK: Repairing and rebuilding

    private func dismiss(_ directory: String) async throws {
        let (path, store) = try openGraph(directory)
        let count = try await store.dismissNotices()
        say(count == 0 ? "\(path) has no notices"
            : "Dismissed \(count) notice\(count == 1 ? "" : "s") of \(path)")
    }

    private func repair(
        _ directory: String, remote given: RemoteOptions?, isAgreed: Bool
    ) async throws {
        let (path, store) = try openGraph(directory)
        let state = try await store.syncState()
        guard state.mode == .synced else { throw LogStoreError.notSynced }
        if state.isRetired { throw LogStoreError.retiredDevice }
        if state.isMergePending { throw LogStoreError.mergePending(store.directory) }
        if let maintenance = state.maintenance { throw GraphStoreError.inMaintenance(maintenance) }
        guard let entry = try context.configuration.load().graph(directory: path) else {
            throw RecoveryError.notConfigured(store.directory)
        }
        if entry.isPaused { throw RecoveryError.paused(store.directory) }
        if let given, given.remote != entry.remote.remote {
            throw ServiceError.notBuilt("Moving a graph to another bucket")
        }
        let new = entry.remote.remote
        if state.remote != new, !state.isMovePending(to: new) {
            try confirm(question(path, from: state.remote, to: entry.remote), isAgreed: isAgreed)
        }
        try await store.requestRepair(of: new)
        let isDone = try await waitForEngine(of: store, "The repair") { state in
            switch state.repair {
            case .reading:
                let read = try await store.syncStatus().segmentsRead
                return "Reading what the bucket holds: \(shownNumber(read)) segments"
            case .sending:
                let unsent = try await store.unsentChanges().count
                return unsent == 0 ? "Looking for files that the bucket lacks"
                    : "Sending what the bucket lacks: \(shownNumber(unsent)) changes are left"
            case nil: return nil
            }
        }
        if isDone, let report = try await store.repairReport() { say(report.description) }
    }

    /// Before a plain repair of another bucket than the graph's.
    private func question(_ path: String, from old: SyncRemote?, to new: RemoteOptions) -> String {
        guard let old else {
            return "\(path) doesn't say which bucket it syncs with. The repair makes it sync with "
                + "\(new.remote). What this device hasn't read or sent in another bucket doesn't "
                + "come along."
        }
        let back = RemoteOptions(endpoint: old.endpoint, bucket: old.bucket, prefix: old.prefix)
        let word = shellQuoted(path)
        return """
            \(path) syncs with \(old), and its configuration names \(new.remote) now. The repair \
            moves the graph there. What this device hasn't read or sent in the old bucket doesn't \
            come along. In a backup from before a move, that can also be what was deleted since. To \
            look in the old bucket first, configure it again, let the graph sync, and then move it:
              ge sync add \(word) \(back.arguments)
              ge sync repair \(word) \(new.arguments)
            """
    }

    private func rebuild(_ directory: String) async throws {
        let (path, store) = try openGraph(directory)
        let state = try await store.syncState()
        if state.isMergePending { throw LogStoreError.mergePending(store.directory) }
        // One that was interrupted goes on.
        if let maintenance = state.maintenance, maintenance != .rebuilding {
            throw GraphStoreError.inMaintenance(maintenance)
        }
        let entry = context.configuration.entry(directory: path)
        let recovery = GraphRecovery(store, entry: entry)
        let configured = try await entry.read()
        let mayResume = configured?.isPaused == false
        if mayResume { try await recovery.pause() }
        do {
            let lock = try await interruptible(
                "If the rebuild had begun, the graph can't be changed until it is finished, by the "
                    + "sync service or by ge sync rebuild"
            ) {
                guard let lock = try await takeLock(store) else {
                    throw ServiceError.serviceBusy(path, isPaused: false)
                }
                context.output("Rebuilding \(path) from its log")
                try await store.rebuildFromLog()
                return lock
            }
            // An engine that began before could only stop at once.
            defer { withExtendedLifetime(lock) {} }
            if mayResume {
                do {
                    try await recovery.resume()
                } catch {
                    throw ServiceError.stillPaused(path, failure: nil, reason: describe(error))
                }
            }
        } catch let failure {
            if mayResume, try await entry.read()?.isPaused == true {
                if case ServiceError.stillPaused = failure { throw failure }
                do {
                    try await recovery.resume()
                } catch {
                    throw ServiceError.stillPaused(
                        path, failure: describe(failure), reason: describe(error))
                }
            }
            throw failure
        }
        say("Rebuilt \(path)")
        if configured?.isPaused == true {
            say("Syncing it is still paused, as before. ge sync resume \(shellQuoted(path)) starts it "
                + "again")
        }
    }

    // MARK: Status

    private func status(_ directory: String?) async throws -> Int32 {
        say(installation())
        if let credentials = context.credentials {
            do {
                say("Credentials: " + (try credentials.accessKeyID().map { "stored for \($0)" }
                    ?? "none (ge sync set-credentials stores them)"))
            } catch {
                say("Credentials: can't be read: \(describe(error))")
            }
        } else {
            say("Credentials: this version can't use the Keychain yet (keychain-not-built)")
        }
        say("Configuration: \(context.configuration.url.path)")
        let configuration = try context.configuration.load()
        var graphs = configuration.graphs.map { (path: $0.directory, entry: Optional($0)) }
        if let directory {
            let path = path(directory)
            graphs = [(path, configuration.graph(directory: path))]
        } else if graphs.isEmpty {
            say("No graphs are configured. ge sync add <dir> syncs one")
        }
        var hasFailed = false
        for (path, entry) in graphs {
            say("\n\(path)")
            do {
                try await GraphStatus.show(path, entry) { say("  \($0)") }
            } catch {
                hasFailed = true
                say("  error: \(describe(error))")
            }
        }
        return hasFailed ? 1 : 0
    }

    private func installation() -> String {
        let link = ProgramLink.url(besideConfiguration: context.configuration.url)
        var text = "Sync service: "
        if let target = ProgramLink.target(link) {
            text += FileManager.default.isExecutableFile(atPath: target)
                ? "installed (\(target))" : "isn't at \(target), where \(link.path) leads"
        } else {
            text += "not installed (the Nodal app installs it)"
        }
        guard let launchctl = context.launchctl else { return text }
        do {
            return text + (try LaunchAgent.isLoaded(launchctl: launchctl) ? ", loaded" : ", not loaded")
        } catch {
            return text + ", and it isn't known whether it is loaded: \(describe(error))"
        }
    }
}

/// Throws unless the directory holds a SQLite graph.
func checkGraph(at path: String) throws {
    if LogStore.isGraph(URL(filePath: path, directoryHint: .isDirectory)) { return }
    throw FileManager.default.fileExists(atPath: path)
        ? ServiceError.notASQLiteGraph(path) : ServiceError.noGraphDirectory(path)
}
