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
        case .setCredentials(let bucket, let accessKeyID):
            try setCredentials(for: bucket, accessKeyID: accessKeyID)
        case .add(let directory, let remote): try await add(directory, remote: remote)
        case .join(let directory, let graph, let remote, merge: true, let isAgreed):
            try await merge(directory, into: graph, remote: remote, isAgreed: isAgreed)
        case .join(let directory, let graph, let remote, merge: false, _):
            try await join(directory, graph: graph, remote: remote)
        case .status(let directory): return try await status(directory)
        case .dismiss(let directory): try await dismiss(directory)
        case .repair(let directory, let remote, let isAgreed):
            try await repair(directory, remote: remote, isAgreed: isAgreed)
        case .rebuild(let directory): try await rebuild(directory)
        case .pause(let directory): try await pause(directory)
        case .resume(let directory): try await resume(directory)
        case .retire(let directory, let device?, _, let isAgreed):
            try await retire(device, of: directory, isAgreed: isAgreed)
        case .retire(let directory, nil, let isForced, _):
            let (path, store) = try openGraph(directory)
            try await ask(.retireThis(isForced: isForced), path, store)
        case .rejoin(let directory): try await rejoin(directory)
        case .allFiles(let directory, let isOn): try await keepAllFiles(directory, isOn)
        }
        return 0
    }

    // MARK: What the commands share

    private func say(_ text: String) { context.output(text) }
    private func warn(_ text: String) { context.errorOutput("warning: \(text)") }

    private func path(_ directory: String) -> String {
        realPath(absolutePath(directory, relativeTo: context.workingDirectory))
    }

    /// The graph in a directory that must hold one.
    private func openGraph(_ directory: String) throws -> (path: String, store: LogStore) {
        let path = path(directory)
        try checkGraph(at: path)
        let url = URL(filePath: path, directoryHint: .isDirectory)
        return (path, try LogStore(at: url, options: .service))
    }

    /// Asks a question that takes a yes to go on.
    private func confirm(
        _ text: String, _ prompt: String = "Go on? [y/N] ", isAgreed: Bool
    ) throws {
        guard isAgreed || context.isInteractive else {
            context.errorOutput(text)
            throw ServiceError.needsConfirmation
        }
        say(text)
        if isAgreed { return }
        let answer = context.readLine(prompt)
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
        // SIGHUP: its terminal was closed. SIGPIPE: nobody reads its output any more.
        let signals = SignalHandlers([SIGINT, SIGTERM, SIGHUP, SIGPIPE]) { _ in
            current.withLock { $0?.cancel() }
        }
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

    /// Waits until no engine syncs the paused graph. If another recovery ends the pause
    /// meanwhile, an engine can be faster, so this pauses the graph again.
    /// - Parameter onPause: called when it has done so.
    /// - Returns: nil if it took too long.
    private func takeLock(
        _ store: LogStore, _ recovery: GraphRecovery, onPause: @escaping @Sendable () -> Void = {}
    ) async throws -> EngineLock? {
        if let lock = try await EngineLock.tryAcquire(graph: store.directory) { return lock }
        say("Waiting for the sync service to stop syncing \(store.directory.path)…")
        let changes = try? context.fileChanges(context.configuration.url)
        let pausing = Task {
            // A graph that isn't configured can't be paused, and has no engine.
            func pause() async { if (try? await recovery.pause()) == true { onPause() } }
            await pause()
            for await _ in changes ?? AsyncStream(unfolding: { nil }) { await pause() }
        }
        let lock: Result<EngineLock?, any Error>
        do {
            lock = .success(try await EngineLock.acquire(
                graph: store.directory, timeout: context.lockPatience))
        } catch {
            lock = .failure(error)
        }
        // So that it doesn't pause the graph after this.
        pausing.cancel()
        await pausing.value
        return try lock.get()
    }

    // MARK: Credentials

    private func setCredentials(for given: BucketID?, accessKeyID: String?) throws {
        _ = try context.requireCredentials()
        if let given {
            try RemoteOptions(endpoint: given.endpoint, bucket: given.bucket, prefix: "")
                .checkEndpoint()
            return try storeCredentials(for: given, accessKeyID: accessKeyID)
        }
        let buckets = try context.configuration.load().bucketsWithCredentials
        guard buckets.count == 1 else { throw ServiceError.whichBucket(buckets) }
        try storeCredentials(for: buckets[0], accessKeyID: accessKeyID)
    }

    /// Asks for the credentials of a bucket that needs some and has none.
    /// - Returns: false if it still has none, since there is no terminal.
    private func askForCredentials(_ remote: RemoteOptions) throws -> Bool {
        guard remote.needsCredentials,
            try context.requireCredentials().accessKeyID(for: remote.bucketID) == nil
        else { return true }
        guard context.isInteractive else { return false }
        say("No credentials for bucket \(remote.bucket) are stored on this Mac yet.")
        try storeCredentials(for: remote.bucketID, accessKeyID: nil)
        return true
    }

    /// The bucket that a command goes to, and has to read first.
    private func requireCredentials(_ remote: RemoteOptions) throws {
        guard try askForCredentials(remote) else {
            throw ServiceError.noCredentials(remote.bucketID)
        }
    }

    private func storeCredentials(for bucket: BucketID, accessKeyID given: String?) throws {
        let store = try context.requireCredentials()
        if given == nil, !context.isInteractive { throw ServiceError.accessKeyIDNeeded }
        let id = (given ?? context.readLine("Access key id: "))
            .trimmingCharacters(in: .whitespacesAndNewlines)
        guard !id.isEmpty else { throw ServiceError.emptyAccessKeyID }
        let secret = context.readSecret("Secret access key: ")
            .trimmingCharacters(in: .whitespacesAndNewlines)
        guard !secret.isEmpty else { throw ServiceError.emptySecret }
        try store.save(S3Credentials(accessKeyID: id, secretAccessKey: secret), for: bucket)
        DarwinNotification.post(ConfigurationFile.changedNotification)
        say("Stored the credentials \(id) for bucket \(bucket.bucket) in \(context.credentialsPlace)")
    }

    // MARK: Beginning to sync

    private func add(_ directory: String, remote given: RemoteOptions?) async throws {
        let (path, store) = try openGraph(directory)
        // Another program that adds the graph meanwhile waits, and then sees what this did.
        let (remote, state, isPaused) = try await context.configuration.change { configuration in
            let entry = configuration.graph(directory: path)
            guard let remote = given ?? entry?.remote else { throw ServiceError.needsRemote(path) }
            try remote.checkEndpoint()
            if remote.needsCredentials { _ = try context.requireCredentials() }
            let state = try await store.syncState()
            if state.isMergePending { throw LogStoreError.mergePending(store.directory) }
            if state.mode == .local { try await switchToSynced(store, path, remote) }
            // A pause is the user's, or belongs to a recovery that is running.
            configuration.set(GraphConfiguration(
                directory: path, ConfiguredGraph(remote: remote, pausedSince: entry?.pausedSince)))
            return (remote, state, entry?.isPaused == true)
        }
        // The engine sends nothing to another bucket by itself.
        let isElsewhere = state.mode == .synced && state.remote != remote.remote
            && state.repairRemote != remote.remote
        if Self.isProtected(path) {
            warn("\(path) is in a folder that macOS protects from background programs, so the sync "
                + "service may get no access to it. Keep graphs elsewhere, such as in ~/Graphs "
                + "(protected-folder)")
        }
        if try !askForCredentials(remote) {
            warn(ServiceError.noCredentials(remote.bucketID).description)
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
        if isPaused {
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
        try requireCredentials(remote)
        let isNew = try LogStore.isFree(url)
        let store = try await setup.join(
            graph, at: url, in: try context.openBucket(remote), options: .service)
        try context.configuration.change {
            // An old entry can be of a graph that was here before.
            let paused = isNew ? nil : $0.graph(directory: path)?.pausedSince
            $0.set(GraphConfiguration(
                directory: path, ConfiguredGraph(remote: remote, pausedSince: paused)))
        }
        // An earlier join can have ended without its command.
        let isJoining = try await store.syncState().maintenance == .joining
        say((isNew ? "Created \(path) as a new device"
                : isJoining ? "\(path) is a new device" : "\(path) is a device already")
            + " of graph \(graph.hex), which syncs with \(remote.remote)")
        let isDone = try await waitForEngine(of: store, "Reading the history") { state in
            state.maintenance == .joining ? try await store.historyProgress()?.description : nil
        }
        if isDone { say("Read the history. \(path) is complete") }
    }

    // MARK: Merging and moving

    private func merge(
        _ directory: String, into graph: GraphID, remote given: RemoteOptions?, isAgreed: Bool
    ) async throws {
        let (path, store) = try openGraph(directory)
        let configured = try context.configuration.load().graph(directory: path)
        guard let remote = given ?? configured?.remote else { throw ServiceError.needsRemote(path) }
        try remote.checkEndpoint()
        let keys = try context.requireKeys()
        // Before it asks for anything.
        if configured?.isPaused == true { throw RecoveryError.paused(store.directory) }
        try requireCredentials(remote)
        try await leave(
            path, store, isAgreed: isAgreed,
            question: { state in
                let now = state.mode == .local ? "isn't synced"
                    : state.isFirstSyncPending ? "hasn't been synced yet"
                    : "syncs with \(state.remote.map { "\($0)" } ?? "a bucket that it doesn't name")"
                return """
                    \(path) (graph \(state.graph.hex)) \(now). The merge makes it a new device of \
                    graph \(graph.hex), which syncs with \(remote.remote), and sends everything \
                    there that it holds. This can't be undone.
                    """
            },
            plan: { recovery in
                try await recovery.planMerge(
                    into: graph, at: remote, in: try context.openBucket(remote), keys: keys)
            })
        say("Merged \(path) into graph \(graph.hex), which syncs with \(remote.remote)")
        try await waitForRepair(of: store)
    }

    private func move(
        _ path: String, _ store: LogStore, from old: RemoteOptions, to new: RemoteOptions,
        isAgreed: Bool
    ) async throws {
        try new.checkEndpoint()
        try requireCredentials(new)
        try await leave(
            path, store, isAgreed: isAgreed,
            question: { state in
                """
                \(path) syncs with \(state.remote ?? old.remote). The move makes it sync with \
                \(new.remote), and sends everything there that it holds.
                """
            },
            plan: { recovery in
                do {
                    return try await recovery.planMove(to: new, in: try context.openBucket(new))
                } catch RecoveryError.alreadySyncs {
                    // Its entry was changed, and nothing has moved.
                    throw ServiceError.configuredElsewhere(path, database: new, entry: old)
                }
            })
        say("Moved \(path) to \(new.remote). Do the same on the graph's other devices, and keep the "
            + "old bucket until each of them has synced with the new one")
        try await waitForRepair(of: store)
    }

    /// Checks, looks at the bucket that the graph leaves, asks, and does the step. If
    /// something has come up since the look, it begins again.
    /// - Parameter question: what the step does, with both buckets.
    private func leave(
        _ path: String, _ store: LogStore, isAgreed: Bool,
        question: (SyncState) -> String,
        plan: @escaping @Sendable (GraphRecovery) async throws -> GraphRecovery.Plan
    ) async throws {
        let entry = context.configuration.entry(directory: path)
        var recovery = GraphRecovery(store, entry: entry)
        recovery.patience = context.lockPatience
        recovery.onWait = context.output
        while true {
            let plan = try await interruptible("Nothing was changed") { [recovery] in
                try await plan(recovery)
            }
            let text = question(try await store.syncState())
            // The look can take long, and nobody could answer.
            if !isAgreed, !context.isInteractive { try confirm(text, isAgreed: false) }
            do {
                let report = plan.needsLook
                    ? try await look(store, configured: try await entry.read()?.remote.remote) : nil
                try confirm(
                    [report?.description, text].compactMap(\.self).joined(separator: "\n"),
                    isAgreed: isAgreed)
                return try await carryOut(plan, after: report, path, recovery)
            } catch LogStoreError.lookAgain {
                say("The graph, or what other devices have sent, has changed meanwhile, so this looks "
                    + "again (look-again)")
            }
        }
    }

    /// The look at the bucket that the graph leaves, which the user sees.
    private func look(
        _ store: LogStore, configured: SyncRemote?
    ) async throws -> LeavingReport {
        say("Looking whether the old bucket has something that this device lacks")
        return try await interruptible(
            "Nothing was changed, and the graph syncs as before. The sync service still ends the "
                + "repair of the old bucket that this began with"
        ) { [context] in
            let look = try await LastLook.begin(store, configured: configured)
            let changes = await store.changes()
            let showing = Task {
                var shown = ""
                func show() async throws {
                    guard let text = try await lookProgress(store), text != shown else { return }
                    context.output(text)
                    shown = text
                    try await Task.sleep(for: .seconds(2))
                }
                try await show()
                for await _ in changes { try await show() }
            }
            let end: Result<LeavingReport, any Error>
            do {
                end = .success(try await look.run(patience: context.patience) { problem in
                    if let problem { context.errorOutput("warning: \(problem)") }
                })
            } catch {
                end = .failure(error)
            }
            // So that it shows nothing after the report.
            showing.cancel()
            _ = await showing.result
            return try end.get()
        }
    }

    private func lookProgress(_ store: LogStore) async throws -> String? {
        let state = try await store.syncState()
        if state.isFirstSyncPending {
            return "Waiting until it is known whether the bucket holds another copy of the graph"
        }
        if let text = try await repairProgress(store, state) { return text }
        let files = try await store.wants().count { $0.reasons.contains(.client) }
        return files == 0 ? nil : "Downloading files that this device lacks: "
            + "\(shownNumber(files)) \(files == 1 ? "is" : "are") left"
    }

    private func carryOut(
        _ plan: GraphRecovery.Plan, after report: LeavingReport?, _ path: String,
        _ recovery: GraphRecovery
    ) async throws {
        // An interruption ends the wait for the service, and otherwise comes too late.
        let end = try await interruptible(
            "Nothing was changed, and the graph syncs as before"
        ) { () -> (error: RecoveryError?, isInterrupted: Bool) in
            do {
                try await recovery.carryOut(plan, after: report)
                return (nil, Task.isCancelled)
            } catch let error as RecoveryError {
                if case .stillPaused = error { return (error, Task.isCancelled) }
                throw error
            }
        }
        if let error = end.error { throw error }
        if end.isInterrupted {
            throw ServiceError.interrupted(
                "It was too late to stop the step, which is done. The sync service sends what the "
                    + "bucket lacks, and ge sync status \(shellQuoted(path)) shows how far it is")
        }
    }

    // MARK: Retiring and rejoining

    private func retire(_ text: String, of directory: String, isAgreed: Bool) async throws {
        let (path, store) = try openGraph(directory)
        let state = try await store.syncState()
        // All this before the question.
        guard state.mode == .synced else { throw LogStoreError.notSynced }
        if state.isRetired { throw LogStoreError.retiredDevice }
        let device = try await store.device(named: text)
        if try context.configuration.load().graph(directory: path)?.isPaused == true {
            throw RecoveryError.paused(store.directory)
        }
        try confirm(
            """
            The device \(try await store.label(of: device)) stops syncing \(path) when it next \
            connects. It keeps the changes made there since, and can rejoin as a new device.
            Retiring it doesn't remove its access. If you give it away, erase it or revoke its \
            credential for the bucket.
            """, isAgreed: isAgreed)
        try await ask(.retire(device), path, store)
    }

    private func rejoin(_ directory: String) async throws {
        let (path, store) = try openGraph(directory)
        let old = try await store.syncState()
        try await ask(.rejoin, path, store)
        if !old.isRetired {
            let id = old.device.hex.prefix(6)
            say("Its old id \(id) isn't retired. ge sync retire \(shellQuoted(path)) \(id) does that")
        }
    }

    /// Has the engine do this. Unlike the other work of the engine, it ends with the command.
    private func ask(
        _ kind: DeviceRequest.Kind, _ path: String, _ store: LogStore
    ) async throws {
        let entry = context.configuration.entry(directory: path)
        let shown = Mutex<(waiting: DeviceRequest.Waiting, time: ContinuousClock.Instant)?>(nil)
        let end = try await interruptible("The request was taken back, and nothing was done") {
            [context] () -> (text: String, isInterrupted: Bool) in
            do {
                let request = try await DeviceRequest.begin(kind, store, entry: entry)
                let outcome = try await request.run(patience: context.patience) { now in
                    var kind = now
                    // Numbers alone change often.
                    (kind.unsent, kind.files) = (min(now.unsent, 1), min(now.files, 1))
                    let isNews = shown.withLock {
                        if let last = $0, last.waiting == kind,
                            ContinuousClock.now - last.time < .seconds(2) { return false }
                        $0 = (kind, .now)
                        return true
                    }
                    if isNews { context.output("\(now)") }
                }
                return ("\(outcome)", Task.isCancelled)
            } catch where Task.isCancelled && !(error is CancellationError) {
                // Such as that the engine may be writing just now.
                return (describe(error), true)
            }
        }
        if end.isInterrupted {
            throw ServiceError.interrupted("It was too late to take the request back. \(end.text)")
        }
        say(end.text)
    }

    // MARK: Pausing

    private func pause(_ directory: String) async throws {
        let (path, store) = try openGraph(directory)
        let entry = context.configuration.entry(directory: path)
        let recovery = GraphRecovery(store, entry: entry)
        if let date = try await entry.read()?.pausedSince {
            say("Syncing \(path) is paused already, since \(shownDate(date))")
        } else {
            try await recovery.pause()
        }
        // The user may be about to copy the directory.
        let lock = try await interruptible("The graph stays paused") {
            try await takeLock(store, recovery)
        }
        guard let lock else { throw ServiceError.serviceBusy(path, isPaused: true) }
        // A recovery that had the lock ends every pause.
        try await recovery.pause()
        withExtendedLifetime(lock) {}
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
        if isMergePending, let remote = try await store.syncState().remote {
            say("Finished the merge that was interrupted. \(path) syncs with \(remote) now")
        }
        say(before?.isPaused == true || isMergePending
            ? "Resumed syncing \(path)" : "Syncing \(path) isn't paused")
    }

    // MARK: Repairing and rebuilding

    private func keepAllFiles(_ directory: String, _ isOn: Bool) async throws {
        let (path, store) = try openGraph(directory)
        guard isOn else {
            try await store.keepAllFiles(false)
            say("This device keeps the files of \(path) that it has, and downloads others only when "
                + "a program asks for them")
            return
        }
        guard try await store.mode() == .synced else { throw LogStoreError.notSynced }
        func shown(_ total: FilesToDownload.Total) -> String {
            "\(shownNumber(total.files)) \(total.files == 1 ? "file" : "files") "
                + "(\(shownSize(total.bytes)))"
        }
        let files = try await store.filesToDownload()
        if files.all.files == 0 {
            say("This device has every file of \(path)")
        } else {
            say("To be downloaded: \(shown(files.all))"
                + (files.replaced.files == 0
                    ? "" : ", of which \(shown(files.replaced)) only for replaced versions"))
        }
        if files.waitingChanges > 0 {
            say("\(shownNumber(files.waitingChanges)) "
                + (files.waitingChanges == 1 ? "change waits" : "changes wait")
                + " for an update of this program, which can't tell yet which files they name "
                + "(upgrade-needed)")
        }
        try await store.keepAllFiles(true)
        say("The sync service keeps every file of the graph on this device from now on, replaced "
            + "versions included")
    }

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
            return try await move(path, store, from: entry.remote, to: given, isAgreed: isAgreed)
        }
        if let given, given.region != entry.region {
            warn("The graph is configured with the region \(entry.region), and the repair doesn't "
                + "change that. ge sync add with the remote options does (region-ignored)")
        }
        let new = entry.remote.remote
        if state.remote != new, !state.isMovePending(to: new) {
            try confirm(
                question(path, from: state.remote, to: entry.remote),
                "Go on without that? [y/N] ", isAgreed: isAgreed)
        }
        try await store.requestRepair(of: new)
        try await waitForRepair(of: store)
    }

    private func waitForRepair(of store: LogStore) async throws {
        let isDone = try await waitForEngine(of: store, "The repair") {
            try await repairProgress(store, $0)
        }
        if isDone, let report = try await store.repairReport() { say(report.description) }
    }

    /// Nil if no repair is asked for or going on.
    private func repairProgress(_ store: LogStore, _ state: SyncState) async throws -> String? {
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
            Add --region to the first if the old bucket needs another region than auto.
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
        let isPaused = try await interruptible(
            "If the rebuild had begun, the graph can't be changed until it is finished, by the "
                + "sync service or by ge sync rebuild"
        ) { () -> Bool in
            // Another pause is the user's, or of a recovery that ends it before it lets go of
            // the lock.
            let isOwnPause = Mutex(false)
            do {
                if try await entry.read() != nil, try await recovery.pause() {
                    isOwnPause.withLock { $0 = true }
                }
                let lock = try await takeLock(store, recovery) { isOwnPause.withLock { $0 = true } }
                guard let lock else {
                    throw ServiceError.serviceBusy(path, isPaused: false)
                }
                // An engine that began before the end of the pause could only stop at once.
                defer { withExtendedLifetime(lock) {} }
                let isStillPaused = try await entry.read()?.isPaused == true
                let isPaused = isStillPaused && !isOwnPause.withLock { $0 }
                context.output("Rebuilding \(path) from its log")
                try await store.rebuildFromLog()
                if !isPaused { try await resume(recovery, path, after: nil) }
                return isPaused
            } catch let failure {
                if case ServiceError.stillPaused = failure { throw failure }
                if isOwnPause.withLock({ $0 }) {
                    try await resume(recovery, path, after: failure)
                }
                throw failure
            }
        }
        say("Rebuilt \(path)")
        if isPaused {
            say("Syncing it is still paused, as before. ge sync resume \(shellQuoted(path)) starts it "
                + "again")
        }
    }

    /// Ends the pause of a rebuild, also of one that was interrupted.
    /// - Parameter failure: why the graph wasn't rebuilt.
    private func resume(
        _ recovery: GraphRecovery, _ path: String, after failure: (any Error)?
    ) async throws {
        do {
            try await Task { try await recovery.resume() }.value
        } catch {
            throw ServiceError.stillPaused(
                path, failure: failure.map(describe), reason: describe(error))
        }
    }

    // MARK: Status

    private func status(_ directory: String?) async throws -> Int32 {
        say(installation())
        let configuration = try context.configuration.load()
        for bucket in configuration.bucketsWithCredentials {
            say("Credentials for bucket \(bucket.bucket) at \(bucket.endpoint): "
                + credentials(of: bucket))
        }
        say("Configuration: \(context.configuration.url.path)")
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

    private func credentials(of bucket: BucketID) -> String {
        guard let credentials = context.credentials else {
            return "this version can't use the Keychain yet (keychain-not-built)"
        }
        do {
            return try credentials.accessKeyID(for: bucket).map { "stored for \($0)" }
                ?? "none (ge sync set-credentials stores them)"
        } catch {
            return "can't be read: \(describe(error))"
        }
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
