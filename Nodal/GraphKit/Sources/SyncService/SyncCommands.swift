import Foundation
import GraphLogStore
import GraphStore
import GraphSync

/// The commands (docs/storage-sync/commands-and-configuration.md, `ge sync`). Each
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
        case .setCredentials(let bucket, let region, let accessKeyID):
            try await setCredentials(for: bucket, region: region, accessKeyID: accessKeyID)
        case .add(let directory, let remote, let isAgreed):
            try await actions(directory).add(remote, isAgreed: isAgreed)
        case .merge(let directory, let graph, let remote, let isAgreed):
            try await actions(directory).merge(into: graph, remote: remote, isAgreed: isAgreed)
        case .join(let directory, let graph, let remote):
            try await join(directory, graph: graph, remote: remote)
        case .status(let directory): return try await status(directory)
        case .now(let directory?, let sendsLargeFiles):
            try await actions(directory).look(sendsLargeFiles: sendsLargeFiles)
        case .now(nil, let sendsLargeFiles):
            return try await lookIntoAll(sendsLargeFiles: sendsLargeFiles)
        case .dismiss(let directory): try await actions(directory).dismissNotices()
        case .repair(let directory, let remote, let isAgreed):
            try await actions(directory).repair(remote, isAgreed: isAgreed)
        case .rebuild(let directory, into: nil):
            do {
                try await actions(directory).rebuild()
            } catch {
                throw LogStoreError.refusedRebuild(of: path(directory), because: error)
            }
        case .rebuild(let directory, let target?):
            return try await GraphRebuild(context: context).rebuild(path(directory), into: path(target))
        case .pause(let directory): try await actions(directory).pause()
        case .resume(let directory): try await actions(directory).resume()
        case .retire(let directory, let device?, _, let isAgreed):
            try await actions(directory).retire(device, isAgreed: isAgreed)
        case .retire(let directory, nil, let isForced, _):
            try await actions(directory).retireThis(isForced: isForced)
        case .rejoin(let directory): try await actions(directory).rejoin()
        case .forget(let directory, let isAgreed):
            try await context.forget(path(directory), isAgreed: isAgreed)
        case .allFiles(let directory, let isOn): try await actions(directory).keepAllFiles(isOn)
        }
        return 0
    }

    // MARK: What the commands share

    private func say(_ text: String) { context.output(text) }
    private func warn(_ text: String) { context.errorOutput("warning: \(text)") }

    private func path(_ directory: String) -> String {
        realPath(absolutePath(directory, relativeTo: context.workingDirectory))
    }

    /// Those of the graph in a directory that must hold one.
    private func actions(_ directory: String) throws -> GraphActions {
        let path = path(directory)
        try checkGraph(at: path)
        let url = URL(filePath: path, directoryHint: .isDirectory)
        return actions(try LogStore(at: url, options: context.storeOptions))
    }

    private func actions(_ store: LogStore) -> GraphActions {
        var actions = GraphActions(store, context)
        actions.askForCredentials = askForCredentials
        return actions
    }

    // MARK: Credentials

    private func setCredentials(
        for given: BucketID?, region: String?, accessKeyID: String?
    ) async throws {
        let configuration = given == nil
            ? try context.configuration.load()
            // Without it, credentials can be stored all the same.
            : (try? context.configuration.load()) ?? ServiceConfiguration()
        let buckets = given.map { [$0] } ?? configuration.bucketsWithCredentials
        guard buckets.count == 1 else { throw ServiceError.whichBucket(buckets) }
        var remote = configuration.remote(
            SyncRemote(endpoint: buckets[0].endpoint, bucket: buckets[0].bucket, prefix: ""))
        if let region { remote.region = region }
        try remote.checkEndpoint()
        try await storeCredentials(for: remote, accessKeyID: accessKeyID)
    }

    /// Asks for the credentials of a bucket that needs some and has none.
    /// - Returns: false if it still has none, since there is no terminal.
    private func askForCredentials(_ remote: RemoteOptions) async throws -> Bool {
        guard remote.needsCredentials,
            try context.credentials.accessKeyID(for: remote.bucketID) == nil
        else { return true }
        guard context.isInteractive else { return false }
        say("No credentials for bucket \(remote.bucket) are stored on this Mac yet.")
        try await storeCredentials(for: remote, accessKeyID: nil)
        return true
    }

    private func storeCredentials(
        for remote: RemoteOptions, accessKeyID given: String?
    ) async throws {
        var id = given
        if id == nil, remote.asksForAccessKeyID {
            guard context.isInteractive else { throw ServiceError.accessKeyIDNeeded }
            id = context.readLine("Access key id: ")
            // Before it asks for the secret.
            if id!.allSatisfy(\.isWhitespace) { throw ServiceError.emptyAccessKeyID }
        }
        let secret = context.readSecret(
            remote.asksForAccessKeyID ? "Secret access key: " : "Shared access signature (SAS): ")
        do {
            let stored = try await context.saveCredentials(for: remote, accessKeyID: id, secret: secret)
            say("Stored the credentials \(stored) for bucket \(remote.bucket) in "
                + context.credentialsPlace)
        } catch let error as ObjectStoreError {
            throw ServiceError.credentialsNotAccepted(remote.bucketID, reason: describe(error))
        }
    }

    // MARK: Joining

    private func join(
        _ directory: String, graph: GraphID?, remote given: RemoteOptions?
    ) async throws {
        let path = path(directory)
        let url = URL(filePath: path, directoryHint: .isDirectory)
        let place = try given ?? context.configuration.load().graph(directory: path)?.remote
        try place?.checkEndpoint()
        // Before it asks for anything.
        try context.places.check(url)
        // Known buckets have some.
        if let place, try await !askForCredentials(place) {
            throw ServiceError.noCredentials(place.bucketID)
        }
        let found = if let graph, let place {
            FoundGraph(graph, at: place)
        } else {
            try await find(graph, at: place, for: path)
        }
        let (graph, remote) = (found.graph, found.remote)
        let (store, isNew, losses) = try await GraphJoin(from: remote, context)
            .join(graph, at: url)
        // An earlier join can have ended without its command.
        let isJoining = try await store.syncState().maintenance == .joining
        say((isNew ? "Created \(path) as a new device"
                : isJoining ? "\(path) is a new device" : "\(path) is a device already")
            + " of graph \(graph.hex), which syncs with \(remote.remote)")
        if let warning = context.places.warning(for: url) { warn(warning) }
        losses.forEach(warn)
        let isDone = try await actions(store).waitForEngine("Reading the history") { state in
            state.maintenance == .joining ? try await store.historyProgress()?.description : nil
        }
        if !isDone { return }
        guard let awaited = try await store.awaitedHistory() else {
            return say("Read the history. \(path) is complete")
        }
        var state = GraphSyncState(nil)
        state.awaited = awaited
        say([state.work, state.whatIsAwaited(advice: .ge)].compactMap(\.self).joined(separator: ". "))
    }

    /// The only graph that a join can mean which doesn't name the graph or its place. Without a place,
    /// it looks into the buckets whose credentials are here. If one of them can't be asked, nobody
    /// knows whether a graph is the only one.
    private func find(
        _ graph: GraphID?, at place: RemoteOptions?, for path: String
    ) async throws -> FoundGraph {
        let remotes = try place.map { [$0] } ?? context.knownBuckets()
        if remotes.isEmpty { throw try context.configuration.load().needsRemote(path) }
        var found: [FoundGraph] = [], unasked: [String] = []
        for remote in remotes {
            do {
                found += try await GraphJoin(from: remote, context).graphsAndBelow()
                    .filter { graph == nil || $0.graph == graph }
            } catch let error as ObjectStoreError where place == nil {
                unasked.append("\(remote.remote): \(describe(error))")
            }
        }
        guard found.count == 1, unasked.isEmpty else {
            throw ServiceError.whichGraph(path, at: place, found: found, unasked: unasked)
        }
        return found[0]
    }

    // MARK: Looking

    /// All look at once. One that can't, or whose database isn't free, doesn't keep the others from it.
    private func lookIntoAll(sendsLargeFiles: Bool) async throws -> Int32 {
        let configuration = try context.configuration.load()
        let graphs = configuration.directories
        if graphs.isEmpty { say(Self.noGraphs) }
        // The first of several handlers to end would take the signals from the others.
        var quiet = context
        quiet.handlesSignals = false
        return try await context.interruptible("The sync service still looks where it was asked to") {
            [commands = SyncCommands(context: quiet)] in
            try await withThrowingTaskGroup(of: Int32.self) { group in
                for path in graphs {
                    group.addTask {
                        do {
                            try configuration.graph(directory: path).map(checkGraph(of:))
                            try await commands.actions(path).look(sendsLargeFiles: sendsLargeFiles)
                            return 0
                        } catch where !Task.isCancelled {
                            commands.context.errorOutput("\(path): \(describe(error))")
                            return 1
                        }
                    }
                }
                return try await group.reduce(0, max)
            }
        }
    }

    private static let noGraphs = "No graphs are configured. ge sync add <dir> syncs one"

    // MARK: Status

    private func status(_ directory: String?) async throws -> Int32 {
        say(installation())
        let configuration = try context.configuration.load()
        for bucket in configuration.bucketsWithCredentials {
            say("Credentials for bucket \(bucket.bucket) at \(bucket.endpoint): "
                + credentials(of: bucket))
        }
        say("Configuration: \(context.configuration.url.path)")
        // An entry that can't be read is shown with its graph, unless it names none.
        for entry in configuration.unreadable where entry.directory == nil {
            say("problem: the sync configuration has an entry that can't be read, since \(entry.reason). "
                + "No graph syncs by it. Correct it in the file, or delete it there "
                + "(unreadable-entry)")
        }
        var graphs = configuration.directories
        if let directory {
            graphs = [path(directory)]
        } else if graphs.isEmpty {
            say(Self.noGraphs)
        }
        var hasFailed = false
        for path in graphs {
            say("\n\(path)")
            do {
                let lines = try await GraphStatus.lines(of: path, configuration, context)
                for line in lines { say("  \(line)") }
            } catch {
                hasFailed = true
                say("  error: \(describe(error))")
            }
        }
        return hasFailed ? 1 : 0
    }

    private func credentials(of bucket: BucketID) -> String {
        do {
            return try context.credentials.accessKeyID(for: bucket).map { "stored for \($0)" }
                ?? "none (\(shellCommand("ge sync set-credentials", bucket.arguments)) stores them)"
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

/// Throws unless the directory of an entry holds a graph. A join that was stopped leaves the entry
/// alone, perhaps with a database that is still empty.
func checkGraph(of entry: GraphConfiguration) throws {
    if (try? LogStore.isFree(entry.url)) == true { throw ServiceError.noGraphOfEntry(entry) }
    try checkGraph(at: entry.directory)
}

/// Throws unless the directory holds a SQLite graph.
func checkGraph(at path: String) throws {
    if LogStore.isGraph(URL(filePath: path, directoryHint: .isDirectory)) { return }
    // Without permission to look, a graph would seem to be one of node files.
    if access("\(path)/graph.sqlite3", F_OK) != 0, [EACCES, EPERM].contains(errno) {
        throw GraphStoreError.fileSystem(path: path, errno: errno)
    }
    if LogStore.lacksDatabase(URL(filePath: path, directoryHint: .isDirectory)) {
        throw GraphStoreError.databaseMissing(URL(filePath: path, directoryHint: .isDirectory))
    }
    throw FileManager.default.fileExists(atPath: path)
        ? ServiceError.notASQLiteGraph(path) : ServiceError.noGraphDirectory(path)
}
