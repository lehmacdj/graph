import Foundation
import GraphEncryption
import GraphLogStore
import GraphStore
@testable import GraphSync
import ObjectStoreTesting
@testable import SyncService
import Synchronization
import Testing

/// What the app needs of a join. The rest is tested with `ge sync join`
/// (SyncCommandTests.swift) and the engine (JoiningTests.swift).
@Suite(.timeLimit(.forHangs)) struct GraphJoinTests {
    private func remote(_ mac: Mac, prefix: String = "p") -> RemoteOptions {
        RemoteOptions(endpoint: mac.bucketURL.absoluteString, bucket: "b", prefix: prefix)
    }

    private func directory(_ name: String, _ mac: Mac) -> URL {
        URL(filePath: mac.path(name), directoryHint: .isDirectory)
    }

    /// Creates graphs, and syncs them into one bucket.
    private func sync(_ names: [String], _ mac: Mac) async throws -> [LogStore] {
        var stores: [LogStore] = []
        for name in names {
            stores.append(try await mac.create(name))
            #expect(try await mac.run(["add", name] + mac.remote).status == 0)
        }
        try await mac.whileServing {
            try await eventually("everything is sent") {
                for store in stores where try await store.unsentChanges().count > 0 { return false }
                return true
            }
        }
        return stores
    }

    private func expectNothing(_ name: String, _ mac: Mac) {
        #expect(!FileManager.default.fileExists(atPath: mac.path(name)))
        #expect(!FileManager.default.fileExists(atPath: mac.configuration.url.path))
    }

    // MARK: Finding graphs

    @Test func findsTheGraphsUnderThePrefix() async throws {
        let mac = Mac(), other = Mac(bucketOf: mac)
        try await other.context.openBucket(remote(mac)).create()
        #expect(try await GraphJoin(from: remote(mac), other.context).graphs() == [])
        let stores = try await sync(["g", "h"], mac)
        var ids: [String] = []
        for store in stores { ids.append(try await store.graphID().hex) }
        #expect(try await GraphJoin(from: remote(mac), other.context).graphs().map(\.hex)
            == ids.sorted())
        #expect(try await GraphJoin(from: remote(mac, prefix: "q"), other.context).graphs() == [])
    }

    /// Others can keep something there too, and a page can be empty before the last one.
    @Test(arguments: ["", "a/b"]) func takesOnlyGraphs(prefix: String) async throws {
        let bucket = InMemoryObjectStore(pageSize: 1)
        let (one, two) = (String(repeating: "0a", count: 16), String(repeating: "b1", count: 16))
        let start = prefix.isEmpty ? "" : prefix + "/"
        for name in [
            "\(one)/devices/v1/directory", "\(one)/ops/v1/x", "\(two)/x", one.uppercased() + "/x",
            "\(one)00/x", "photos/\(one)/x", String(repeating: "c", count: 32), "x",
        ] { try await bucket.put(start + name, .data(Data([1]))) }
        try await bucket.put("other/\(String(repeating: "dd", count: 16))/x", .data(Data([1])))
        let setup = SyncSetup(
            remote: SyncRemote(endpoint: "https://e", bucket: "b", prefix: prefix),
            keys: InMemoryGraphKeyStore())
        let front = AwkwardStore(base: bucket, holds: { _ in false })
        #expect(try await setup.graphs(in: front).map(\.hex) == [one, two])
    }

    @Test func needsCredentials() {
        let mac = Mac()
        let remote = RemoteOptions(endpoint: "https://e", bucket: "b", prefix: "p")
        #expect(throws: ServiceError.noCredentials(remote.bucketID)) {
            try GraphJoin(from: remote, mac.context)
        }
    }

    /// A mistyped secret, and a cancellation while the bucket is asked and when it has just answered.
    @Test func keepsStoredCredentialsUntilTheBucketAcceptsOthers() async throws {
        let bucket = InMemoryObjectStore(), isHeld = Mutex(true), wasHeld = Mutex(false)
        func mac(isLate: Bool) -> Mac {
            Mac {
                $0.bucket = { _, credentials in
                    // Until then nothing else has them.
                    let given = try credentials()
                    #expect(given.accessKeyID == "new")
                    return AwkwardStore(
                        base: bucket,
                        holds: { _ in
                            wasHeld.withLock { $0 = true }
                            return isHeld.withLock { $0 }
                        },
                        isLate: isLate)
                }
            }
        }
        let remote = RemoteOptions(endpoint: "https://e", bucket: "b", prefix: "p")
        let old = S3Credentials(accessKeyID: "old", secretAccessKey: "good")
        for isLate in [false, true] {
            let mac = mac(isLate: isLate)
            mac.credentials.save(old, for: remote.bucketID)
            wasHeld.withLock { $0 = false }
            let task = Task { [context = mac.context] in
                try await context.saveCredentials(
                    for: remote, accessKeyID: "new", secret: "hush")
            }
            try await eventually("the request") { wasHeld.withLock { $0 } }
            #expect(mac.credentials.load(for: remote.bucketID) == old)
            task.cancel()
            await #expect(throws: CancellationError.self) { try await task.value }
            #expect(mac.credentials.load(for: remote.bucketID) == old)
        }

        isHeld.withLock { $0 = false }
        let refusal = ObjectStoreError.http(
            status: 403, code: "SignatureDoesNotMatch", message: nil, request: "GET b")
        let refusing = InMemoryObjectStore()
        let other = Mac { $0.bucket = { _, _ in refusing } }
        // Also if none are stored, since all of the user's devices would get the mistyped ones.
        for stored in [nil, old] {
            if let stored { other.credentials.save(stored, for: remote.bucketID) }
            await refusing.inject(.init(.list, error: refusal))
            await #expect(throws: refusal) {
                try await other.context.saveCredentials(
                    for: remote, accessKeyID: "new", secret: "hush")
            }
            #expect(other.credentials.load(for: remote.bucketID) == stored)
        }
        // The id and the secret change together.
        try await other.context.saveCredentials(for: remote, accessKeyID: "new", secret: "hush")
        #expect(other.credentials.load(for: remote.bucketID)
            == S3Credentials(accessKeyID: "new", secretAccessKey: "hush"))
    }

    // MARK: Joining

    @Test func takesTheKeyCode() async throws {
        let mac = Mac(), keys = InMemoryGraphKeyStore(), other = Mac(bucketOf: mac, keys: keys)
        let stores = try await sync(["g", "h"], mac)
        let graph = try await stores[0].graphID()
        let join = try GraphJoin(from: remote(mac), other.context)
        func error(_ code: String?) async throws -> String {
            do {
                try await join.join(graph, at: directory("new", other), code: code)
                return ""
            } catch { return describe(error) }
        }
        #expect(try await error(nil).contains("(key-not-here)"))
        #expect(try await error("gk1-x").contains("(invalid-key-code)"))
        let wrong = try await GraphActions(stores[1], mac.context).keyCode()
        let refusal = try await error(wrong)
        #expect(refusal.contains("(wrong-graph-key)") && !refusal.contains(wrong))
        expectNothing("new", other)
        #expect(await keys.items(of: graph).isEmpty)

        #expect(try await error(try await GraphActions(stores[0], mac.context).keyCode()) == "")
        #expect(await keys.items(of: graph).count == 1)
        #expect(try await join.join(graph, at: directory("again", other)).isNew)
    }

    @Test func leavesWhatIsThere() async throws {
        let mac = Mac(), other = Mac(bucketOf: mac)
        let graph = try await sync(["g"], mac)[0].graphID()
        let join = try GraphJoin(from: remote(mac), other.context)
        let local = try await other.create("local")
        let error = await #expect(throws: SyncSetupError.self) {
            try await join.join(graph, at: directory("local", other))
        }
        #expect(SyncAdvice.app.adapted("\(try #require(error))", of: directory("local", other))
            .hasSuffix("which can't be undone. Choose another name for the new one (merge-needed)"))
        #expect(try await local.mode() == .local)
        try FileManager.default.createDirectory(
            at: directory("files", other), withIntermediateDirectories: false)
        try Data().write(to: directory("files", other).appending(path: "x"))
        await #expect(throws: SyncSetupError.directoryNotEmpty(directory("files", other))) {
            try await join.join(graph, at: directory("files", other))
        }
        #expect(!FileManager.default.fileExists(atPath: other.configuration.url.path))
    }

    /// An entry is left from a graph that was moved away. With its pause or mark, the new device
    /// would never sync, and with its bucket, it would look for the graph elsewhere.
    @Test func replacesAnOldEntry() async throws {
        let mac = Mac(), other = Mac(bucketOf: mac)
        let store = try await sync(["g"], mac)[0]
        let old = RemoteOptions(endpoint: "https://e", bucket: "old", prefix: "q", region: "r")
        try other.configuration.change {
            $0.set(GraphConfiguration(
                directory: other.path("new"),
                ConfiguredGraph(
                    testGraph, remote: old, pausedSince: .now, recoveries: [RecoveryMark(.merge)])))
        }
        let (copy, isNew, _) = try await GraphJoin(from: remote(mac), other.context)
            .join(try await store.graphID(), at: directory("new", other))
        #expect(isNew)
        let graph = try await store.graphID()
        #expect(try other.configuration.load().graphs.map(\.graph)
            == [ConfiguredGraph(graph, remote: remote(mac))])
        try await other.whileServing {
            try await eventually("the history") { try await copy.historyProgress() == nil }
        }
        #expect(try await copy.nodes() == store.nodes())
    }

    /// A graph was moved away while its move waits. The join would end the request for good.
    @Test func keepsARequestThatWaits() async throws {
        let mac = Mac(), other = Mac(bucketOf: mac)
        let graph = try await sync(["g"], mac)[0].graphID()
        let old = RemoteOptions(endpoint: "https://e", bucket: "old", prefix: "q")
        var entry = ConfiguredGraph(graph, remote: remote(mac))
        entry.origin = GraphOrigin(
            .move, from: GraphPlace(graph, old.remote), to: entry.place,
            device: DeviceID(uncheckedBytes: Data(repeating: 1, count: 16)))
        try other.configuration.change { [entry] in
            $0.set(GraphConfiguration(directory: other.path("new"), entry))
        }
        await #expect { try await GraphJoin(from: remote(mac), other.context)
            .join(graph, at: directory("new", other))
        } throws: { "\($0)".contains("(move-pending)") }
        #expect(!FileManager.default.fileExists(atPath: other.path("new")))
        #expect(try other.configuration.load().graphs.map(\.graph) == [entry])
    }

    /// The bucket can hold the only copy of a graph, so a prefix that no new place can have is no
    /// obstacle.
    @Test func joinsAndMergesUnderAnyPrefix() async throws {
        let mac = Mac(), other = Mac(bucketOf: mac)
        let graph = try await sync(["g"], mac)[0].graphID()
        let bucket = mac.bucketURL.appending(path: "b"), files = FileManager.default
        for name in try files.contentsOfDirectory(atPath: bucket.path) where name.hasPrefix("p%2F") {
            try files.moveItem(
                at: bucket.appending(path: name),
                to: bucket.appending(path: "my graphs" + name.dropFirst()))
        }
        let place = mac.remote.dropLast() + ["my graphs"]
        _ = try await other.create("h")
        try await other.whileServing {
            for command in [["join", "new"], ["join", "--merge", "--yes", "h", graph.hex]] {
                let (status, text) = try await other.run(command + place)
                #expect(status == 0, "\(text)")
            }
        }
        for name in ["new", "h"] {
            let entry = try other.configuration.load().graph(directory: other.path(name))
            #expect(entry?.graphID == graph && entry?.prefix == "my graphs")
        }
    }

    /// Only if the prefix can be why.
    @Test func saysWhyNothingIsFound() async throws {
        let mac = Mac(), id = testGraph.hex
        try await mac.context.openBucket(remote(mac)).create()
        _ = try await mac.create("h")
        for (prefix, advice) in [
            ("a./b", "Perhaps it is the prefix: its part \"a.\" ends with a dot, which some object "
                + "storage leaves out. Check in the bucket how it is spelled there"),
            ("\u{fc}", "Perhaps it is the prefix: its part \"\u{fc}\" has \"\u{fc}\". Check in the "
                + "bucket how it is spelled there"),
            ("p", nil),
        ] {
            for (command, code) in [
                (["join", "new", id], "(graph-not-found)"), (["join", "new"], "(which-graph)"),
                (["join", "--merge", "--yes", "h", id], "(graph-not-found)"),
            ] {
                let (status, text) = try await mac.run(command + mac.remote.dropLast() + [prefix])
                #expect(status == 1)
                #expect(text.contains(code), "\(text)")
                #expect(text.contains(advice ?? "Perhaps") == (advice != nil), "\(text)")
            }
        }
        expectNothing("new", mac)
    }

    // MARK: Interruptions

    /// Stopped after the entry was written. An older entry can't stay beside the new graph.
    @Test func entryComesFirst() async throws {
        let mac = Mac(), other = Mac(bucketOf: mac)
        let graph = try await sync(["g"], mac)[0].graphID()
        try other.configuration.change {
            $0.set(GraphConfiguration(
                directory: other.path("p/new"),
                ConfiguredGraph(testGraph, remote: remote(mac, prefix: "q"), pausedSince: .now)))
        }
        // Its parent is a file, so no directory can be made there.
        try Data().write(to: directory("p", other))
        let join = try GraphJoin(from: remote(mac), other.context)
        await #expect(throws: GraphStoreError.self) {
            try await join.join(graph, at: directory("p/new", other))
        }
        #expect(try other.configuration.load().graphs.map(\.graph)
            == [ConfiguredGraph(graph, remote: remote(mac))])
        let (status, text) = try await other.run(["status"])
        #expect(status == 1)
        #expect(text.contains(
            "`ge sync join \(other.path("p/new")) \(graph.hex) "
                + "\(remote(mac).arguments)` goes on with it"), "\(text)")
        #expect(text.contains("(no-graph-directory)"))
        #expect(try other.configuration.load().withoutAGraph.map(\.graphID) == [graph])
        try FileManager.default.removeItem(at: directory("p", other))
        #expect(try await join.join(graph, at: directory("p/new", other)).isNew)
        #expect(try other.configuration.load().graphs.count == 1)
        #expect(try await other.run(["status"]).status == 0)
        #expect(try other.configuration.load().withoutAGraph == [])
    }

    /// Two graphs are joined into one directory at the same moment. The second join begins once the
    /// first one has written its entry, and would go as far as it can before the first one goes on.
    @Test func twoGraphsIntoOneDirectory() async throws {
        let mac = Mac(), other = Mac(bucketOf: mac)
        let stores = try await sync(["g", "h"], mac)
        let graphs = [try await stores[0].graphID(), try await stores[1].graphID()]
        let new = directory("new", other), old = remote(mac)
        let secondIsAsFar = DispatchSemaphore(value: 0), firstIsDone = DispatchSemaphore(value: 0)
        let second = Mutex<Task<Bool, any Error>?>(nil)
        var (one, two) = (other.context, other.context)
        two.configuration.onWait = { secondIsAsFar.signal() }
        two.configuration.flushFiles = { _ in
            secondIsAsFar.signal()
            firstIsDone.wait()
        }
        one.configuration.flushFiles = { [two] _ in
            second.withLock {
                $0 = Task { try await GraphJoin(from: old, two).join(graphs[1], at: new).isNew }
            }
            secondIsAsFar.wait()
        }
        let (store, isNew, _) = try await GraphJoin(from: old, one).join(graphs[0], at: new)
        firstIsDone.signal()
        #expect(isNew)
        let task = try #require(second.withLock { $0 })
        await #expect(throws: SyncSetupError.mergeNeeded(new, graphs[1])) { try await task.value }
        #expect(try await store.graphID() == graphs[0])
        #expect(try other.configuration.load().graphs.map(\.graphID) == [graphs[0]])
    }

    /// The database would outlast an entry that a power failure takes.
    @Test func entryIsFlushedFirst() async throws {
        let mac = Mac(), other = Mac(bucketOf: mac)
        let graph = try await sync(["g"], mac)[0].graphID()
        var context = other.context
        context.configuration.flushFiles = { _ in throw POSIXError(.ENOSPC) }
        let new = directory("new", other)
        await #expect(throws: ServiceError.self) {
            try await GraphJoin(from: remote(mac), context).join(graph, at: new)
        }
        #expect(!FileManager.default.fileExists(atPath: new.path))
        #expect(try other.configuration.load().withoutAGraph.count == 1)
    }

    /// While it lists, while it reads the directory, and when that has just come.
    @Test func givenUp() async throws {
        let mac = Mac()
        let graph = try await sync(["g"], mac)[0].graphID()
        for (isLate, isListing) in [(false, true), (false, false), (true, false)] {
            let held = Mutex(false)
            let other = Mac(bucketOf: mac) {
                $0.bucket = { remote, credentials in
                    AwkwardStore(
                        base: try remote.objectStore(credentials: credentials),
                        holds: { _ in
                            held.withLock { $0 = true }
                            return true
                        },
                        isLate: isLate)
                }
            }
            let join = try GraphJoin(from: remote(mac), other.context)
            let task = Task {
                if isListing { return try await join.graphs().count }
                return try await join.join(graph, at: directory("new", other)).isNew ? 1 : 0
            }
            try await eventually("the request") { held.withLock { $0 } }
            task.cancel()
            await #expect(throws: CancellationError.self) { try await task.value }
            expectNothing("new", other)
        }
    }

    /// The program ends while it creates the graph, or before the graph is configured.
    @Test(arguments: [false, true]) func goesOnAfterACrash(isCreated: Bool) async throws {
        let mac = Mac(), other = Mac(bucketOf: mac)
        let store = try await sync(["g"], mac)[0]
        let graph = try await store.graphID()
        let new = directory("new", other)
        if isCreated {
            _ = try LogStore.create(
                at: new, mode: .synced, graph: graph, remote: other.place,
                key: try await store.syncState().key, isJoining: true, options: .test)
        } else {
            try FileManager.default.createDirectory(
                at: new.appending(path: "blobs"), withIntermediateDirectories: true)
            try Data().write(to: new.appending(path: "graph.sqlite3"))
            #expect(try LogStore.isFree(new))
        }
        let (copy, isNew, _) = try await GraphJoin(from: remote(mac), other.context).join(graph, at: new)
        #expect(isNew != isCreated)
        try await other.whileServing {
            try await eventually("the history") { try await copy.historyProgress() == nil }
        }
        #expect(try await copy.nodes() == store.nodes())
    }
}

/// A bucket whose listings have an empty page before each one, and which can hold a request until
/// the caller gives up.
private struct AwkwardStore: PassingObjectStore {
    let base: any ObjectStore
    let holds: @Sendable (String) -> Bool
    /// The answer comes all the same.
    var isLate = false

    private func hold(_ key: String) async throws {
        guard holds(key) else { return }
        do {
            try await Task.sleep(for: .seconds(60))
        } catch {
            if !isLate { throw error }
        }
    }

    func get(_ key: String, unless known: ETag?, limit: Int64?) async throws -> ReadResult {
        try await hold(key)
        return try await base.get(key, unless: known, limit: limit)
    }
    func list(
        prefix: String, delimiter: String?, startAfter: String?, continuationToken: String?,
        maxKeys: Int?
    ) async throws -> ListPage {
        try await hold(prefix)
        let isReal = continuationToken?.hasPrefix("real ") == true
        guard isReal else {
            return ListPage(
                objects: [], commonPrefixes: [],
                nextContinuationToken: "real \(continuationToken ?? "")")
        }
        let token = String(continuationToken!.dropFirst(5))
        return try await base.list(
            prefix: prefix, delimiter: delimiter, startAfter: startAfter,
            continuationToken: token.isEmpty ? nil : token, maxKeys: maxKeys)
    }
}
