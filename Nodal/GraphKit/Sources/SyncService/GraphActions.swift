import Foundation
import GraphEncryption
import GraphLogStore
import GraphStore
import GraphSync
import Synchronization

/// What a user can do with the syncing of a graph
/// (docs/storage-sync/commands-and-configuration.md). `ge sync` and the app's sync
/// settings run the same code. Each action writes what it did to the context's output, and
/// throws if it couldn't.
public struct GraphActions: Sendable {
    let context: ServiceContext
    let path: String
    let store: LogStore
    private let warnings = Warnings()
    /// Asks for the credentials of a bucket that needs some and has none. False if it still
    /// has none.
    var askForCredentials: @Sendable (RemoteOptions) async throws -> Bool

    public init(_ store: LogStore, _ context: ServiceContext) {
        self.store = store
        self.context = context
        path = realPath(store.directory.path)
        askForCredentials = { [credentials = context.credentials] remote in
            try !remote.needsCredentials || credentials.accessKeyID(for: remote.bucketID) != nil
        }
    }

    // MARK: What the actions share

    func say(_ text: String) { context.output(text) }

    /// Once for each text.
    private func warn(_ text: String) {
        if warnings.texts.withLock({ $0.insert(text).inserted }) { context.errorOutput("warning: \(text)") }
    }

    /// The reason in an error, which needn't repeat a warning.
    private func reason(_ problem: String) -> String {
        warnings.texts.withLock { $0.contains(problem) }
            ? "the warning above says what is in the way" : problem
    }

    private final class Warnings: Sendable {
        let texts = Mutex<Set<String>>([])
    }

    /// Says how far it is, which the next one replaces.
    func progress(_ text: String) { (context.showProgress ?? context.output)(text) }

    private var canAsk: Bool { context.isInteractive || context.confirm != nil }

    /// Asks a question that takes a yes to go on.
    private func confirm(
        _ text: String, _ prompt: String = "Go on? [y/N] ", isAgreed: Bool
    ) async throws {
        try await context.requireYes(text, prompt, isAgreed: isAgreed)
    }

    /// The change can have waited long for another program's, and the user can have ended it.
    private func changeConfiguration<T>(
        _ body: (inout ServiceConfiguration) async throws -> T
    ) async throws -> T {
        try await context.configuration.change { configuration in
            if Task.isCancelled { throw ServiceError.interrupted("Nothing was changed") }
            return try await body(&configuration)
        }
    }

    /// Waits for the engine, and shows its progress and what is in its way.
    /// - Parameter work: what the engine does, for messages.
    /// - Parameter progress: what to show, or nil when the work is done.
    /// - Parameter showsProblems: false if what is recorded is about something else.
    /// - Parameter sends: whether the work includes uploads, and so can wait for Wi-Fi.
    /// - Returns: false if no engine runs. Then this has said so.
    func waitForEngine(
        _ work: String, showsProblems: Bool = true, sends: Bool = false,
        progress: @escaping @Sendable (SyncState) async throws -> String?
    ) async throws -> Bool {
        let name = shellQuoted(path)
        let end = try await context.interruptible(
            "\(work) goes on when the sync service runs, and "
                + "\(shellCommand("ge sync status", name)) shows how far it is"
        ) { () -> EngineWait<Void> in
            var shown = ""
            var last = ContinuousClock.now - .seconds(60)
            return try await LogStore.waitForEngine(of: store, patience: context.patience) {
                let state = try await store.syncState()
                guard let text = try await progress(state) else { return (.ended(()), "") }
                if text != shown, ContinuousClock.now - last > .seconds(2) {
                    self.progress(text)
                    (shown, last) = (text, .now)
                }
                let problem = !showsProblems ? nil
                    : sends ? try await store.obstacleToSending(state) : state.lastError
                if let problem { warn(problem) }
                return (.waiting(problem: problem), text)
            }
        }
        switch end {
        case .ended: return true
        case .tooLong(let problem): throw ServiceError.stoppedWaiting(problem: reason(problem))
        case .noEngine:
            let entry = try context.configuration.load().graph(directory: path)
            if let entry, entry.graph.isStopped {
                show(entry.graph.stops(of: store.directory))
                say("\(work) goes on after that")
            } else {
                say("The sync service doesn't sync \(path) now. \(work) goes on when "
                    + "it does. \(shellCommand("ge sync status", name)) says more (sync-service-not-running)")
            }
            return false
        }
    }

    private func show(_ stops: [RecoveryError]) {
        for stop in stops { say("\(stop)") }
    }

    var recovery: GraphRecovery {
        var recovery = GraphRecovery(store, entry: context.configuration.entry(directory: path))
        recovery.patience = context.lockPatience
        recovery.onWait = progress
        return recovery
    }

    /// The bucket that an action goes to, and has to read first.
    private func requireCredentials(_ remote: RemoteOptions) async throws {
        guard try await askForCredentials(remote) else {
            throw ServiceError.noCredentials(remote.bucketID)
        }
    }

    /// Refuses the prefix of a place that somebody gives for the graph, if it is a new one for it.
    public func checkPrefix(of given: RemoteOptions) async throws {
        try checkPrefix(
            of: given, context.configuration.load().graph(directory: path)?.remote,
            await store.syncState())
    }

    private func checkPrefix(
        of given: RemoteOptions, _ configured: RemoteOptions?, _ state: SyncState
    ) throws {
        if [configured?.remote, state.remote].contains(given.remote) { return }
        try given.checkPrefix()
    }

    /// Stores credentials that were entered for an action, once the bucket has accepted them.
    public func saveCredentials(
        for remote: RemoteOptions, accessKeyID: String?, secret: String
    ) async throws {
        progress("Trying the credentials")
        try await context.interruptible("Nothing was changed") { [context] in
            _ = try await context.saveCredentials(
                for: remote, accessKeyID: accessKeyID, secret: secret)
        }
    }

    // MARK: Beginning to sync

    /// Syncs the graph. One that is synced already only gets its configuration. Asks first if that
    /// names another graph.
    /// - Parameter given: nil for the one that is configured already.
    public func add(_ given: RemoteOptions?, isAgreed: Bool = false) async throws {
        try context.places.check(store.directory)
        var (graph, state, replaced) = try await whatToAdd(given, context.configuration.load())
        var (hasCredentials, isAdded) = (false, false)
        var losses: [String] = []
        var agreed: Replaced?
        var ended: GraphOrigin?
        while !isAdded {
            if let replaced, replaced != agreed {
                try await confirm(replaced, isAgreed: isAgreed)
                agreed = replaced
            }
            let asked = graph.remote.bucketID
            // Nobody waits for the user's answer, and the switch looks into the bucket with it.
            hasCredentials = try await askForCredentials(graph.remote)
            // Another program that adds the graph meanwhile waits, and then sees what this did.
            (graph, state, replaced, isAdded) = try await changeConfiguration { [agreed] configuration in
                let (graph, state, replaced) = try await whatToAdd(given, configuration)
                // One that was faster can have named another graph or bucket, for which nobody was
                // asked.
                guard graph.remote.bucketID == asked, replaced == nil || replaced == agreed else {
                    return (graph, state, replaced, false)
                }
                // The sync service was faster than the answer, which is about a graph that is part of
                // the other one now.
                if let agreed, agreed.graph != state.graph {
                    throw RecoveryError.placeChanged(store.directory)
                }
                if state.mode == .local { try await switchToSynced(graph.remote, configuration) }
                losses = configuration.losses(path, replacedBy: graph.remote)
                ended = graph.origin == nil ? configuration.graph(directory: path)?.origin : nil
                configuration.set(GraphConfiguration(directory: path, graph))
                return (graph, state, replaced, true)
            }
        }
        let remote = graph.remote
        // The engine sends nothing to another place by itself.
        let change = state.mode == .local ? nil
            : RemoteHasChanged(store.directory, state, configured: graph.place)
        warnOfPlace()
        if !hasCredentials {
            warn(ServiceError.noCredentials(remote.bucketID).description)
        }
        if let ended {
            say("The configuration of \(path) doesn't ask any more for \(ended.what)")
        }
        if let origin = graph.origin {
            warn(RecoveryError.movePending(store.directory, origin, isStopped: graph.isStopped)
                .description)
        } else if let change {
            if given == nil {
                say("The configuration of \(path) stays as it is. The graph's database is probably a "
                    + "backup from before the graph was moved or merged")
            }
            warn(context.advice.adapted(change.description, of: store.directory))
            if given != nil, !state.isRetired, let old = state.remote {
                say((context.advice == .app ? ""
                    : "To move a graph, it is better to leave its configuration as it is, and to run "
                        + "ge sync repair with the new bucket options, since that looks at the old "
                        + "bucket first. ") + lookingFirst(in: old, before: remote))
            }
        } else {
            say("Syncing \(path) (graph \(state.graph.hex)) with \(remote.remote)")
        }
        await warnOfCopies(of: state.graph, elsewhereThan: remote.remote)
        for stop in graph.stops(of: store.directory) { warn("\(stop)") }
        losses.forEach(warn)
        if graph.origin == nil, change == nil {
            // Until then, a device that joins shows an empty graph.
            let isRepairing = try await store.syncState().repair != nil
            let unsent = try await store.unsentChanges().count
            let isSent = !isRepairing && unsent == 0
            let place = context.advice == .app ? "the sync settings here say"
                : "\(shellCommand("ge sync status", shellQuoted(path))) says"
            say((isSent ? "On another device: "
                : "Once \(place) that everything is sent, the graph can be joined on another device: ")
                + (context.advice == .app
                ? "“Join a synced graph…” with \(remote.remote) and the graph id \(state.graph.hex)"
                : "ge sync join <dir> \(state.graph.hex) \(remote.arguments)"))
        }
    }

    /// An entry of another graph than the directory holds. A backup from before a merge was probably
    /// put there, whose edits nobody would see in a graph of its own.
    private struct Replaced: Equatable {
        /// What the directory holds.
        var graph: GraphID
        /// What the entry names.
        var remote: RemoteOptions
        var configured: GraphPlace
        var origin: GraphOrigin?
    }

    private func confirm(_ replaced: Replaced, isAgreed: Bool) async throws {
        let (graph, other) = (replaced.graph.hex, replaced.configured.graph.hex)
        let (no, yes) = context.advice == .app ? ("cancel", "Going on") : ("answer no", "A yes")
        var lines = ["\(path) holds graph \(graph), but its configuration names graph \(other)"]
        if let origin = replaced.origin {
            lines.append("A \(origin.kind.name) into the place that it names waits (move-pending). To "
                + "let that go on, \(no). \(yes) ends it")
        } else {
            lines.append("If \(graph) was merged into \(other), \(no) and run this, or its "
                + "edits reach no device that has merged:")
            lines.append("  " + mergeCommand(into: replaced.configured.graph, at: replaced.remote))
        }
        // There, nothing else asks.
        if context.advice == .app { lines.append("\(yes) syncs \(graph) as a graph of its own") }
        try await confirm(
            lines.joined(separator: "\n"), "Sync \(graph) as a graph of its own instead? [y/N] ",
            isAgreed: isAgreed)
    }

    /// The entry that the graph gets with this configuration, what the graph is now, and what the
    /// user has to agree to. Throws if it can't be added.
    private func whatToAdd(
        _ given: RemoteOptions?, _ configuration: ServiceConfiguration
    ) async throws -> (graph: ConfiguredGraph, state: SyncState, replaced: Replaced?) {
        let entry = configuration.graph(directory: path)?.graph
        let state = try await store.syncState()
        try configuration.checkNothingWaitsElsewhere(state, store.directory)
        // The entry of another graph says nothing of where this one is.
        let known = entry?.graph == state.graph ? entry?.remote : nil
        guard let remote = given ?? known ?? state.remote.map({ configuration.remote($0) })
            ?? entry?.remote
        else { throw configuration.needsRemote(path) }
        try remote.checkEndpoint()
        if let given { try checkPrefix(of: given, entry?.remote, state) }
        if state.mode == .local, let maintenance = state.maintenance {
            throw GraphStoreError.inMaintenance(maintenance)
        }
        // What stops the graph isn't for this command to end.
        var graph = entry ?? ConfiguredGraph(state.graph, remote: remote)
        // The switch would give the database another device id, and so the request would be lost.
        if state.mode == .local { try graph.checkNothingWaits(store.directory) }
        // One that is still joining has no edits that the other graph could lack, and can't merge.
        let isSame = graph.graph == state.graph
        let replaced = isSame || state.maintenance == .joining ? nil
            : Replaced(
                graph: state.graph, remote: graph.remote, configured: graph.place,
                origin: graph.origin)
        // A request that waits ends only by the user's decision.
        if !isSame || (given != nil && given?.remote != graph.remote.remote) {
            graph.origin = nil
        }
        (graph.graph, graph.remote) = (state.graph, remote)
        return (graph, state, replaced)
    }

    /// Copies of a graph on this device exchange their edits only through one bucket.
    private func warnOfCopies(of graph: GraphID, elsewhereThan remote: SyncRemote) async {
        for entry in (try? context.configuration.load().graphs) ?? [] where entry.directory != path {
            let url = URL(filePath: entry.directory, directoryHint: .isDirectory)
            // What is wrong with another graph is not for here.
            guard let other = try? await LogStore(at: url, options: .service).syncState(),
                other.graph == graph, let theirs = other.remote, theirs != remote
            else { continue }
            warn("\(entry.directory) is a copy of the same graph and syncs with another bucket, "
                + "\(theirs), so the two don't exchange their edits (copy-in-another-bucket)")
        }
    }

    /// Whether something syncs with this directory of a `file:` endpoint already. If it isn't
    /// there then, its drive is away, and nothing may take its place.
    private func isBegun(
        _ remote: RemoteOptions, _ configuration: ServiceConfiguration
    ) async throws -> Bool {
        let own = try await store.syncState().remote.map { configuration.remote($0) }
        return (configuration.graphs.map(\.remote) + [own].compactMap(\.self))
            .contains { $0.localBucket == remote.localBucket }
    }

    private func switchToSynced(
        _ remote: RemoteOptions, _ configuration: ServiceConfiguration
    ) async throws {
        let isBegun = try await isBegun(remote, configuration)
        let setup = SyncSetup(remote: remote.remote, keys: context.keys)
        var bucket: (any ObjectStore)?
        var problem: String?
        do {
            bucket = try context.openBucket(remote)
        } catch ServiceError.noCredentials {
            // The caller says so.
        } catch {
            problem = describe(error)
        }
        let added = try await context.interruptible("Nothing was changed") { [store, bucket] in
            try await setup.add(store, to: bucket, isBegun: isBegun)
        }
        guard case .switched(let couldNotLook) = added else {
            return  // another program was faster
        }
        say("Switched \(path) from local to synced")
        if let problem = couldNotLook ?? problem {
            warn("Couldn't look whether the bucket holds this graph already. The sync service looks "
                + "before it sends anything: \(problem)")
        }
        // The app offers the code itself.
        if context.advice == .ge {
            say("If every copy of the graph's key is lost, nobody can read the bucket any more. The "
                + "Nodal app can show the key as a code to save")
        }
    }

    /// The sync service may not reach the graph.
    private func warnOfPlace() {
        if let warning = context.places.warning(for: store.directory) { warn(warning) }
    }

    /// Syncs the graph with this bucket, whatever it did before: a graph that syncs with another
    /// one moves, after a question.
    public func configure(_ remote: RemoteOptions) async throws {
        let entry = try context.configuration.load().graph(directory: path)
        let state = try await store.syncState()
        if state.mode == .synced, let entry, entry.graphID == state.graph,
            entry.remote.remote != remote.remote, state.remote != remote.remote {
            return try await repair(remote)
        }
        try await add(remote)
    }

    /// The code from which another device can get the graph's key. Only for the user's eyes.
    public func keyCode() async throws -> String {
        let state = try await store.syncState()
        guard state.mode == .synced else { throw LogStoreError.notSynced }
        guard let id = state.key, let item = try await context.keys.items(of: state.graph)[id]
        else { throw ServiceError.keyNotHere }
        return try GraphKeys(graph: state.graph, storedKey: item, id: id).key.code
    }

    /// Gets the key of a synced graph from its key code. The code is stored nowhere, and no
    /// message has it. A key that isn't the graph's isn't stored.
    public func enterKeyCode(_ code: String) async throws {
        let state = try await store.syncState()
        guard state.mode == .synced else { throw LogStoreError.notSynced }
        if let id = state.key {
            try await context.keys.store(code: code, of: state.graph, needed: id)
        } else {
            // The engine hasn't found out yet which key it is, so the bucket has to say.
            let configuration = try context.configuration.load()
            guard let remote = configuration.graph(directory: path)?.remote
            else { throw try await lacksEntry(configuration) }
            // It says at once if it isn't one.
            _ = try GraphKey(code: code)
            try await requireCredentials(remote)
            progress("Looking which key the graph has")
            try await context.interruptible("Nothing was changed") { [context] in
                let bucket = try context.openBucket(remote)
                _ = try await SyncSetup(remote: remote.remote, keys: context.keys)
                    .find(state.graph, in: bucket, code: code)
            }
        }
        // The engine looks for the key again.
        context.tellService()
        say("This device has the key of the graph now")
    }

    // MARK: Merging and moving

    /// Merges the graph into another one, after a question.
    /// - Parameter code: that graph's key code, if this device may lack the key.
    public func merge(
        into graph: GraphID, remote given: RemoteOptions?, code: String? = nil, isAgreed: Bool = false
    ) async throws {
        let configuration = try context.configuration.load()
        let configured = configuration.graph(directory: path)
        guard let remote = given ?? configured?.remote else { throw configuration.needsRemote(path) }
        try remote.checkEndpoint()
        let keys = context.keys
        // Before it asks for anything.
        try context.places.check(store.directory)
        try configured?.graph.checkNothingWaits(store.directory)
        try configured?.graph.checkNotStopped(store.directory)
        try await requireCredentials(remote)
        // Soon, but also if it fails after it has replaced the entry.
        var hasWarned = false
        defer { if !hasWarned { warnOfLosses(since: configuration) } }
        let origin = try await leave(
            for: remote, isAgreed: isAgreed,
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
                do {
                    return try await recovery.planMerge(
                        into: graph, at: remote, in: try context.openBucket(remote), keys: keys,
                        code: code)
                } catch RecoveryError.alreadySyncs {
                    try await checkEntry(leadsTo: GraphPlace(graph, remote.remote))
                    throw RecoveryError.alreadySyncs(store.directory, graph, remote.remote)
                }
            })
        warnOfLosses(since: configuration)
        hasWarned = true
        warnOfPlace()
        guard try await waitForStep(origin) else { return }
        say("Merged \(path) into graph \(graph.hex), which syncs with \(remote.remote)")
        try await waitForRepair()
    }

    /// For a graph that is at this place already: throws if its entry names another one.
    private func checkEntry(leadsTo place: GraphPlace) async throws {
        let state = try await store.syncState()
        guard let entry = try context.configuration.load().graph(directory: path)?.graph,
            entry.place != place,
            let change = RemoteHasChanged(store.directory, state, configured: entry.place)
        else { return }
        throw change
    }

    /// Waits until an engine starts, which first takes the graph to its new place. After
    /// `graph-already-exists`, a merge leads to where the graph is, and only the device changes.
    /// - Returns: false if no engine runs. Then this has said so.
    private func waitForStep(_ origin: GraphOrigin) async throws -> Bool {
        let name = origin.kind.name
        return try await waitForEngine("The \(name)", showsProblems: false) {
            $0.place == origin.to && !origin.fits($0)
                ? nil : "Waiting for the sync service to begin the \(name)"
        }
    }

    /// - Parameter warning: what the user has to know first, if nothing can look at the old bucket.
    private func move(
        to new: RemoteOptions, warning: String? = nil, isAgreed: Bool
    ) async throws {
        try new.checkEndpoint()
        try await checkPrefix(of: new)
        try await requireCredentials(new)
        let graph = try await store.syncState().graph
        let origin = try await leave(
            for: new, isAgreed: isAgreed, prompt: warning.map { _ in "Go on without that? [y/N] " },
            question: { state in
                warning ?? """
                \(path) syncs with \(state.remote.map { "\($0)" } ?? "a bucket that it doesn't name"). \
                The move makes it sync with \(new.remote), and sends everything there that it holds.
                """
            },
            plan: { recovery in
                do {
                    return try await recovery.planMove(
                        to: new, in: try context.openBucket(new),
                        isBegun: try await isBegun(new, context.configuration.load()))
                } catch RecoveryError.alreadySyncs {
                    // Its entry was changed, and nothing has moved.
                    try await checkEntry(leadsTo: GraphPlace(graph, new.remote))
                    throw RecoveryError.alreadySyncs(store.directory, graph, new.remote)
                }
            })
        say("Move the graph on its other devices too, and keep the old bucket until each of them has "
            + "synced with the new one")
        guard try await waitForStep(origin) else { return }
        say("Moved \(path) to \(new.remote)")
        try await waitForRepair()
    }

    /// Checks, looks at the bucket that the graph leaves, asks, and writes the request. If
    /// something has come up since the look, it begins again.
    /// - Parameter question: what the step does, with both buckets.
    /// - Returns: the request.
    private func leave(
        for new: RemoteOptions, isAgreed: Bool, prompt: String? = nil,
        question: (SyncState) -> String,
        plan: @escaping @Sendable (GraphRecovery) async throws -> GraphRecovery.Plan
    ) async throws -> GraphOrigin {
        let entry = context.configuration.entry(directory: path)
        let recovery = recovery
        while true {
            let plan = try await context.interruptible("Nothing was changed") {
                try await plan(recovery)
            }
            let text = question(try await store.syncState())
            // The look can take long, and nobody could answer.
            if !isAgreed, !canAsk { try await confirm(text, isAgreed: false) }
            do {
                let report = plan.needsLook
                    ? try await look(configured: try await entry.read()?.place) : nil
                let large = try await largeFilesWait(for: new)
                    ? "All files above 20 MB are sent to the new place, also those that were sent before, "
                        + "and wait for Wi-Fi there." : nil
                try await confirm(
                    [report?.description, large, text].compactMap(\.self).joined(separator: "\n"),
                    prompt ?? "Go on? [y/N] ", isAgreed: isAgreed)
                try await carryOut(plan, after: report)
                return plan.origin
            } catch LogStoreError.lookAgain {
                say("The graph, or what other devices have sent, has changed meanwhile, so this looks "
                    + "again (look-again)")
            }
        }
    }

    /// Whether this device has files that wait for Wi-Fi if they are sent to this bucket.
    private func largeFilesWait(for new: RemoteOptions) async throws -> Bool {
        guard let changes = context.conditions(for: new), try await store.hasLargeFile() else { return false }
        for await now in changes() { return now.isMetered != false }
        return true
    }

    /// The look at the bucket that the graph leaves, which the user sees.
    private func look(configured: GraphPlace?) async throws -> LeavingReport {
        say("Looking whether the old bucket has something that this device lacks")
        return try await context.interruptible(
            "Nothing was changed, and the graph syncs as before. The sync service still ends the "
                + "repair of the old bucket that this began with"
        ) {
            let elsewhere = try await context.configuration.load()
                .waitingElsewhere(store.syncState(), store.directory)
            let look = try await LastLook.begin(
                store, configured: configured, oldPath: elsewhere?.directory)
            let changes = await store.changes()
            let showing = Task {
                var shown = ""
                func show() async throws {
                    guard let text = try await lookProgress(), text != shown else { return }
                    self.progress(text)
                    shown = text
                    try await Task.sleep(for: .seconds(2))
                }
                try await show()
                for await _ in changes { try await show() }
            }
            let end: Result<LeavingReport, any Error>
            do {
                end = .success(try await look.run(patience: context.patience) { problem in
                    if let problem { warn(problem) }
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

    private func lookProgress() async throws -> String? {
        let state = try await store.syncState()
        if state.isFirstSyncPending {
            return "Waiting until it is known whether the bucket holds another copy of the graph"
        }
        // A repair that only waits for Wi-Fi doesn't keep the files from coming.
        if try await store.activity().held?.isRestOfRepair != true,
            let text = try await repairProgress(state) { return text }
        let files = try await store.wants().count { $0.reasons.contains(.client) }
        return files == 0 ? nil : "Downloading files that this device lacks: "
            + "\(shownNumber(files)) \(files == 1 ? "is" : "are") left"
    }

    private func carryOut(
        _ plan: GraphRecovery.Plan, after report: LeavingReport?
    ) async throws {
        // An interruption ends the wait for the lock, and otherwise comes too late.
        let isInterrupted = try await context.interruptible(
            "Nothing was changed, and the graph syncs as before"
        ) {
            try await recovery.carryOut(plan, after: report)
            return Task.isCancelled
        }
        if isInterrupted {
            throw ServiceError.interrupted(
                "It was too late to take the request back. The sync service does the rest, and "
                    + "\(shellCommand("ge sync status", shellQuoted(path))) shows how far it is")
        }
    }

    // MARK: Retiring and rejoining

    /// Retires another device, after a question.
    /// - Parameter text: its name, or the first digits of its id.
    public func retire(_ text: String, isAgreed: Bool = false) async throws {
        let state = try await store.syncState()
        // All this before the question.
        guard state.mode == .synced else { throw LogStoreError.notSynced }
        if state.isRetired { throw LogStoreError.retiredDevice }
        let device = try await store.device(named: text)
        let entry = try context.configuration.load().graph(directory: path)?.graph
        try entry?.checkNothingWaits(store.directory)
        try entry?.checkNotStopped(store.directory)
        try await confirm(
            """
            The device \(try await store.label(of: device)) stops syncing \(path) when it next \
            connects. It keeps the changes made there since, and can rejoin as a new device.
            Retiring it doesn't remove its access. If you give it away, erase it. If it was lost or \
            stolen, revoke the bucket's credential, which all your devices share, then take the \
            device out of your Apple Account, and only then enter a new credential. After retiring it, \
            replace the graph's key, which that device still has: infra/README.md in the repository \
            says how, under “A lost or stolen device”.
            """, isAgreed: isAgreed)
        try await ask(.retire(device))
    }

    /// Retires this device, once everything is sent, unless that is forced.
    public func retireThis(isForced: Bool) async throws {
        try await ask(.retireThis(isForced: isForced))
    }

    public func rejoin() async throws {
        let old = try await store.syncState()
        try await ask(.rejoin)
        if !old.isRetired {
            let id = old.device.hex.prefix(6)
            say("Its old id \(id) isn't retired. "
                + "\(shellCommand("ge sync retire", shellQuoted(path), String(id))) does that")
        }
    }

    private func ask(_ kind: DeviceRequest.Kind) async throws {
        do {
            say(try await request(kind, patience: context.patience).text(of: store.directory))
        } catch DeviceRequestError.notSent(
            let unsent, let files, let isRepairing, let isListing, let problem, let held)
        {
            throw DeviceRequestError.notSent(
                unsent: unsent, files: files, isRepairing: isRepairing, isListing: isListing,
                reason: reason(problem), held: held)
        } catch DeviceRequestError.gaveUp(let problem) {
            throw DeviceRequestError.gaveUp(reason: reason(problem))
        }
    }

    /// Has the engine do this. Unlike the other work of the engine, it ends with the command.
    /// - Parameter isForRemoval: whether a question follows that says what is in the way, and what
    ///   wouldn't wait for it.
    func request(
        _ kind: DeviceRequest.Kind, patience: Duration, isForRemoval: Bool = false
    ) async throws -> DeviceRequest.Outcome {
        let entry = context.configuration.entry(directory: path)
        let shown = Mutex<(waiting: DeviceRequest.Waiting, time: ContinuousClock.Instant)?>(nil)
        let rest = isForRemoval
            ? "\(store.directory.lastPathComponent) stays on this device"
            : "The request was taken back, and nothing was done"
        let end = try await context.interruptible(rest) { () -> (outcome: DeviceRequest.Outcome?, tooLate: String?) in
            do {
                let request = try await DeviceRequest.begin(kind, store, entry: entry)
                let outcome = try await request.run(patience: patience, waitsForWiFi: !isForRemoval) { now in
                    var now = now
                    if !isForRemoval, let problem = now.problem {
                        warn(problem)
                        now.problem = nil
                    }
                    var kind = now
                    // Numbers alone change often.
                    (kind.unsent, kind.files, kind.held) = (min(now.unsent, 1), min(now.files, 1), nil)
                    let isNews = shown.withLock {
                        if let last = $0, last.waiting == kind,
                            ContinuousClock.now - last.time < .seconds(2) { return false }
                        $0 = (kind, .now)
                        return true
                    }
                    if isNews { self.progress(now.text(offersForce: !isForRemoval)) }
                }
                return (outcome, Task.isCancelled ? outcome.text(of: store.directory) : nil)
            } catch where Task.isCancelled && !(error is CancellationError) {
                // Such as that the engine may be writing just now.
                return (nil, describe(error))
            }
        }
        guard let outcome = end.outcome, end.tooLate == nil else {
            throw ServiceError.interrupted("It was too late to take the request back. \(end.tooLate ?? "")")
        }
        return outcome
    }

    // MARK: Pausing

    /// Says what was lost if an entry that couldn't be read has been replaced since then.
    private func warnOfLosses(since old: ServiceConfiguration) {
        old.losses(path, since: context.configuration).forEach(warn)
    }

    /// What to say if a command needs the graph's entry, and there is none that can be read.
    private func lacksEntry(_ configuration: ServiceConfiguration) async throws -> any Error {
        guard let entry = configuration.unreadable(directory: path) else {
            return RecoveryError.notConfigured(store.directory)
        }
        let isBucketKnown = try await store.syncState().remote != nil
        return ServiceError.unreadableEntry(path, reason: entry.reason, isBucketKnown: isBucketKnown)
    }

    public func pause() async throws {
        let configuration = try context.configuration.load()
        if configuration.graph(directory: path) == nil {
            try await recovery.waitWithoutEntry()
            throw try await lacksEntry(configuration)
        }
        let recovery = recovery
        if let date = try await recovery.pause() {
            say("Syncing \(path) is paused already, since \(date.shown)")
        }
        try await context.interruptible("The graph stays paused") { try await recovery.waitForPause() }
        say("Syncing \(path) is paused. What you change waits here until "
            + shellCommand("ge sync resume", shellQuoted(path)))
    }

    public func resume() async throws {
        let configuration = try context.configuration.load()
        guard configuration.graph(directory: path) != nil else {
            throw try await lacksEntry(configuration)
        }
        let recovery = recovery
        let before = try await context.interruptible(
            "What stopped the graph stays until \(shellCommand("ge sync resume", shellQuoted(path))) is run again"
        ) { try await recovery.resume() }
        say(before?.isStopped == true
            ? "Resumed syncing \(path)" : "Syncing \(path) isn't paused")
        if let origin = before?.origin {
            say("The \(origin.kind.name) that waits ends when the sync service next syncs the graph")
        }
    }

    // MARK: Looking into the bucket

    /// Looks what is new in the bucket, and throws if that couldn't be done. Doesn't wait for what the
    /// engine sends afterwards.
    /// - Parameter sendsLargeFiles: whether the large files that are here may go up over any connection.
    public func look(sendsLargeFiles: Bool = false) async throws {
        let end = ContinuousClock.now + context.patience
        guard try await store.mode() == .synced else { throw LogStoreError.notSynced }
        let configuration = try context.configuration.load()
        guard let entry = configuration.graph(directory: path) else {
            throw try await lacksEntry(configuration)
        }
        try entry.graph.checkNotStopped(store.directory)
        guard try EngineLock.isHeld(graph: store.directory) else {
            throw ServiceError.engineNotRunning(path)
        }
        if sendsLargeFiles {
            try await store.sendAnywhere()
            // Said now, since it holds too if the look fails.
            say("The files above 20 MB that are here now go up over any connection, as soon as the bucket "
                + "can be reached, unless it refuses them. Those that come later wait for Wi-Fi again")
        }
        let request = try await store.requestLook(by: end)
        let answer = try await context.interruptible("The sync service looks all the same") {
            [store] in try await store.lookAnswer(to: request, by: end)
        }
        if let answer {
            if let problem = answer.problem { throw ServiceError.lookFailed(path, problem: problem) }
            say("Looked into the bucket of \(path)")
            if !sendsLargeFiles, let held = try await store.activity().held {
                say(held.line(store.directory))
            }
            return
        }
        try context.configuration.load().graph(directory: path)?.graph.checkNotStopped(store.directory)
        throw try EngineLock.isHeld(graph: store.directory)
            ? ServiceError.lookNotEnded(path) : ServiceError.engineNotRunning(path)
    }

    // MARK: Repairing and rebuilding

    public func keepAllFiles(_ isOn: Bool) async throws {
        guard isOn else {
            try await store.keepAllFiles(false)
            say("This device keeps the files of \(path) that it has, and downloads others only when "
                + "a program asks for them")
            return
        }
        let state = try await store.syncState()
        guard state.mode == .synced else { throw LogStoreError.notSynced }
        func shown(_ total: FilesToDownload.Total) -> String {
            "\(shownNumber(total.files)) \(total.files == 1 ? "file" : "files") "
                + "(\(shownSize(total.bytes)))"
        }
        let files = try await context.interruptible("Nothing was changed") { [store] in
            try await store.filesToDownload()
        }
        var lines: [String] = []
        var (choices, conditions) = (["Go on"], DeviceConditions(isMetered: nil))
        let remote = state.remote.map {
            RemoteOptions(endpoint: $0.endpoint, bucket: $0.bucket, prefix: $0.prefix)
        }
        if files.all.files > 0, let changes = remote.flatMap(context.conditions) {
            for await now in changes() { conditions = now; break }
        }
        if files.all.files == 0 {
            lines.append("This device has every file of \(path)")
        } else {
            lines.append("To be downloaded: \(shown(files.all))"
                + (files.replaced.files == 0
                    ? "" : ", of which \(shown(files.replaced)) only for replaced versions"))
            let stillLoad = ". Files that you open still load"
            let metered = "This device is on mobile data, a hotspot or in Low Data Mode"
            switch (conditions.isMetered, conditions.savesPower) {
            case (true, false):
                lines.append("\(metered), so they wait for Wi-Fi\(stillLoad)")
                choices = ["Wait for Wi-Fi", "Load over mobile data now"]
            case (true, true):
                lines.append("\(metered), and in Low Power Mode, so they wait until it is on Wi-Fi, and "
                    + "plugged in or out of Low Power Mode\(stillLoad)")
                choices = ["Wait", "Load over mobile data now"]
            case (false, true):
                lines.append("Low Power Mode is on, so they wait until it is off or this device is "
                    + "plugged in\(stillLoad)")
                // The device can lose its Wi-Fi before all of them are here.
                choices = ["Wait", "Load now, also over mobile data"]
            default: break
            }
            let left = shownSize(UInt64(LogStore.spaceLeftFree))
            if let free = store.freeSpace(),
                files.all.bytes > UInt64(max(0, free - LogStore.spaceLeftFree))
            {
                lines.append("They don't all fit: the disk has \(shownSize(UInt64(free))) free, and "
                    + "\(left) of it is left alone. The download stops there, and goes on by itself once "
                    + "there is more space (not-enough-space)")
            }
            #if os(iOS) && !targetEnvironment(macCatalyst)
            lines.append("Files are downloaded only while this app is open. The screen stays on while they "
                + "arrive")
            #endif
        }
        if files.waitingChanges > 0 {
            lines.append("\(shownNumber(files.waitingChanges)) "
                + (files.waitingChanges == 1 ? "change waits" : "changes wait")
                + " for an update of this program, which can't tell yet which files they name "
                + "(upgrade-needed)")
        }
        var choice = 0
        if let confirm = context.confirm {
            guard let chosen = await confirm(lines.joined(separator: "\n"), choices) else {
                throw ServiceError.declined
            }
            choice = chosen
        } else {
            for line in lines { say(line) }
        }
        try await store.keepAllFiles(true, anywhere: choice == 1)
        say("The sync service keeps every file of the graph on this device from now on, replaced "
            + "versions included")
    }

    public func dismissNotices() async throws {
        let count = try await store.dismissNotices()
        say(count == 0 ? "\(path) has no notices"
            : "Dismissed \(count) notice\(count == 1 ? "" : "s") of \(path)")
    }

    /// Puts back into the bucket what it lacks.
    /// - Parameter given: that of another bucket moves the graph there, after a question.
    public func repair(_ given: RemoteOptions? = nil, isAgreed: Bool = false) async throws {
        let state = try await store.syncState()
        guard state.mode == .synced else { throw LogStoreError.notSynced }
        if state.isRetired { throw LogStoreError.retiredDevice }
        if let maintenance = state.maintenance { throw GraphStoreError.inMaintenance(maintenance) }
        let configuration = try context.configuration.load()
        guard let entry = configuration.graph(directory: path) else {
            // As for a merge, the request makes the entry. A graph that was taken away while its
            // move waited gets there like this, since `add` refuses it.
            if let given, configuration.unreadable(directory: path) == nil {
                return try await move(to: given, isAgreed: isAgreed)
            }
            throw try await lacksEntry(configuration)
        }
        try entry.graph.checkNothingWaits(store.directory)
        try entry.graph.checkNotStopped(store.directory)
        let place = entry.graph.place
        if place.graph != state.graph {
            // It may have been merged since, and then nobody would see its edits elsewhere.
            try await checkEntry(leadsTo: state.place)
            throw RecoveryError.placeChanged(store.directory)
        }
        if let given, given.remote != entry.remote.remote {
            return try await move(to: given, isAgreed: isAgreed)
        }
        if let given, given.region != entry.region {
            let add = shellCommand("ge sync add", shellQuoted(path), given.arguments)
            warn("The graph is configured with the region \(entry.region), and the repair doesn't "
                + "change that. \(add) does (region-ignored)")
        }
        if place != state.place {
            // Somebody has changed the entry, which was no request.
            let others = try await otherGraphs(than: state.graph, at: entry.remote)
            let warning = question(from: state.remote, to: entry.remote)
            return try await move(
                to: entry.remote,
                warning: [others, warning].compactMap(\.self).joined(separator: "\n"),
                isAgreed: isAgreed)
        }
        // While nobody can change the entry, no move or merge can come between.
        try await changeConfiguration { configuration in
            guard let now = configuration.graph(directory: path)?.graph else {
                throw try await lacksEntry(configuration)
            }
            try now.checkNothingWaits(store.directory)
            try now.checkNotStopped(store.directory)
            guard now.place == place, try await store.syncState().place == place else {
                throw RecoveryError.placeChanged(store.directory)
            }
            try await store.requestRepair()
        }
        try await waitForRepair()
    }

    private func waitForRepair() async throws {
        let isDone = try await waitForEngine("The repair", sends: true) {
            try await repairProgress($0)
        }
        if isDone, let report = try await store.repairReport() { say(report.description) }
    }

    /// Nil if no repair is asked for or going on.
    private func repairProgress(_ state: SyncState) async throws -> String? {
        switch state.repair {
        case .reading:
            guard let read = try await store.repairProgress()?.segmentsRead else { return nil }
            return "Reading what the bucket holds: \(shownNumber(Int(read))) segments"
        case .sending:
            let unsent = try await store.unsentChanges().count
            return unsent == 0 ? "Looking for files that the bucket lacks"
                : "Sending what the bucket lacks: \(shownNumber(unsent)) changes are left"
        case nil: return nil
        }
    }

    private func mergeCommand(into graph: GraphID? = nil, at remote: RemoteOptions) -> String {
        graph.map { shellCommand("ge sync join --merge", shellQuoted(path), $0.hex, remote.arguments) }
            ?? "ge sync join --merge \(shellQuoted(path)) <graph id> \(remote.arguments)"
    }

    /// What to say if a bucket holds other graphs, but not this one, which was then probably
    /// merged into one of them.
    private func otherGraphs(than graph: GraphID, at remote: RemoteOptions) async throws -> String? {
        try await requireCredentials(remote)
        progress("Looking which graphs are in \(remote.remote)")
        let found = try await context.interruptible("Nothing was changed") { [context] in
            try await GraphJoin(from: remote, context).graphs()
        }
        if found.isEmpty || found.contains(graph) { return nil }
        let merge = found.count == 1
            ? mergeCommand(into: found[0], at: remote) : mergeCommand(at: remote)
        return """
            \(remote.remote) doesn't hold this graph (\(graph.hex)), but \
            \(found.count == 1 ? "another one" : "others"): \
            \(found.map(\.hex).joined(separator: ", ")). If this graph was merged into \
            \(found.count == 1 ? "that one" : "one of them"), don't go on: \(merge) \
            merges this copy into it. The repair would put it there as a graph of its own, whose \
            edits reach no other device.
            """
    }

    /// Before a plain repair of another bucket than the graph's.
    private func question(from old: SyncRemote?, to new: RemoteOptions) -> String {
        guard let old else {
            return "\(path) doesn't say which bucket it syncs with. The repair makes it sync with "
                + "\(new.remote). What this device hasn't read or sent in another bucket doesn't "
                + "come along."
        }
        return """
            \(path) syncs with \(old), and its configuration names \(new.remote) now. The repair \
            moves the graph there. What this device hasn't read or sent in the old bucket doesn't \
            come along. In a backup from before a move, that can also be what was deleted since. \
            \(lookingFirst(in: old, before: new)).
            """
    }

    /// How to move the graph after all as if its configuration hadn't been changed.
    private func lookingFirst(in old: SyncRemote, before new: RemoteOptions) -> String {
        if context.advice == .app {
            return """
                To look in the old bucket first, choose “Change the storage” in the sync settings with \
                \(old), and with its region if it needs another one than auto. Let the graph sync, and \
                then choose “Change the storage” again with \(new.remote)
                """
        }
        let back = RemoteOptions(endpoint: old.endpoint, bucket: old.bucket, prefix: old.prefix)
        let word = shellQuoted(path)
        return """
            To look in the old bucket first, configure it again, let the graph sync, and then move it:
              \(shellCommand("ge sync add", word, back.arguments))
              \(shellCommand("ge sync repair", word, new.arguments))
            Add --region to the first if the old bucket needs another region than auto
            """
    }

    public func rebuild() async throws {
        let recovery = recovery
        let hasBegun = Mutex(false)
        let hasLost = Mutex(false)
        try await context.interruptible(hasBegun.withLock { $0 }
            ? "The rebuild had begun. If it isn't done, the graph can't be changed until the sync "
                + "service or \(shellCommand("ge sync rebuild", shellQuoted(path))) finishes it"
            : "Nothing was changed"
        ) {
            do {
                let found = try await recovery.rebuild {
                    hasBegun.withLock { $0 = true }
                    self.progress("Rebuilding \(path) from its log")
                }
                hasLost.withLock { $0 = found }
            } catch {
                throw LogStoreError.refusedRebuild(
                    of: path, isSynced: (try? await store.mode()) == .synced, because: error)
            }
        }
        say("Rebuilt \(path)")
        if hasLost.withLock({ $0 }) { say("But \(LogStore.lostChanges)") }
        show(try context.configuration.load().graph(directory: path)?.graph
            .stops(of: store.directory) ?? [])
    }
}
