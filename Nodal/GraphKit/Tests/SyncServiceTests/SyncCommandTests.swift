import Foundation
import GraphEncryption
@testable import GraphLogStore
import GraphStore
import GraphSync
import Security
@testable import SyncService
import Synchronization
import Testing

extension LogStore.Options {
    static let test = LogStore.Options(program: "test")
}

/// For entries whose directory holds nothing that a test looks at.
let testGraph = GraphID(uncheckedBytes: Data(repeating: 7, count: 16))

extension LogStore {
    fileprivate func setState(of change: Int, _ state: Int) async throws {
        try await transaction(by: .engine) {
            try db.run("UPDATE change SET state = ? WHERE n = ?", [Int64(state), Int64(change)])
        }
    }

    /// An interrupted rebuild goes on with what is left.
    fileprivate func loseChanges() throws {
        try db.execute("DELETE FROM change; INSERT INTO meta VALUES ('maintenance', 'rebuilding')")
    }

    fileprivate func setMaintenance(_ maintenance: Maintenance?) async throws {
        try await transaction(by: .engine) { try tables.setMaintenance(maintenance) }
    }

    /// - Returns: the version before.
    @discardableResult
    fileprivate func setVersion(_ version: Int64) throws -> Int64 {
        let old = try db.row("PRAGMA user_version")!.int(0)
        try db.execute("PRAGMA user_version = \(version)")
        return old
    }
}

/// A Mac with a configuration, keys and credentials of its own. Several share a bucket.
final class Mac: Sendable {
    let root = temporaryDirectory()
    let bucketURL: URL
    let keys: InMemoryGraphKeyStore
    let credentials = InMemoryCredentialStore()
    private let printed = Mutex("")
    private let answers = Mutex<[String]>([])
    private let isServing = Mutex(false)
    /// A test can change how the commands and the service behave.
    let adjust: @Sendable (inout ServiceContext) -> Void

    init(
        bucketOf other: Mac? = nil, keys: InMemoryGraphKeyStore? = nil,
        adjust: @escaping @Sendable (inout ServiceContext) -> Void = { _ in }
    ) {
        bucketURL = other?.bucketURL ?? root.appending(path: "remote", directoryHint: .isDirectory)
        self.keys = keys ?? other?.keys ?? InMemoryGraphKeyStore()
        self.adjust = adjust
    }

    var remote: [String] {
        ["--endpoint", bucketURL.absoluteString, "--bucket", "b", "--prefix", "p"]
    }
    var configuration: ConfigurationFile {
        ConfigurationFile(url: root.appending(path: "support/config.json"))
    }
    var place: SyncRemote {
        SyncRemote(endpoint: bucketURL.absoluteString, bucket: "b", prefix: "p")
    }

    var context: ServiceContext {
        var context = ServiceContext(
            configuration: configuration, workingDirectory: root, keys: keys, credentials: credentials)
        context.programName = "ge sync"
        context.output = { [self] line in printed.withLock { $0 += line + "\n" } }
        context.errorOutput = context.output
        context.readLine = { [self] _ in answers.withLock { $0.isEmpty ? "" : $0.removeFirst() } }
        context.readSecret = context.readLine
        // How long something takes says nothing. A test that is about giving up has a patience of its own.
        (context.patience, context.lockPatience) = (.seconds(3_600), .seconds(3_600))
        adjust(&context)
        return context
    }

    /// Runs a command, and gives its status and what it printed.
    /// - Parameter onOutput: gets each text that it prints, before the command goes on.
    func run(
        _ words: [String], answers: [String]? = nil,
        onOutput: @escaping @Sendable (String) -> Void = { _ in }
    ) async throws -> (status: Int32, text: String) {
        var context = context
        // The service of a test can begin late on a busy machine. A command that gave up on it
        // after a second would end with status 0 before its work is done.
        if isServing.withLock({ $0 }) { context.storeOptions.handOver = .seconds(60) }
        let text = Mutex("")
        context.output = { line in
            text.withLock { $0 += line + "\n" }
            onOutput(line)
        }
        context.errorOutput = context.output
        if let answers {
            self.answers.withLock { $0 = answers }
            context.isInteractive = true
        }
        let command = try Invocation.parse(words, programName: "ge sync").command
        return (await GraphSyncd.execute(command, context), text.withLock { $0 })
    }

    /// What the service said.
    var log: String { printed.withLock { $0 } }

    func path(_ name: String) -> String { realPath(absolutePath(name, relativeTo: root)) }
    func store(_ name: String) throws -> LogStore {
        try LogStore(at: URL(filePath: path(name), directoryHint: .isDirectory), options: .test)
    }
    func create(_ name: String) async throws -> LogStore {
        let store = try LogStore.create(
            at: root.appending(path: name, directoryHint: .isDirectory), options: .test)
        try await store.write { _ = try $0.createNode() }
        return store
    }

    /// Runs the service for a while.
    func whileServing<T: Sendable>(_ body: () async throws -> T) async throws -> T {
        let (ends, end) = AsyncStream.makeStream(of: Void.self)
        let service = Task { [context] in try await ServiceRunner(context: context).run(until: ends) }
        isServing.withLock { $0 = true }
        defer { isServing.withLock { $0 = false } }
        let result: Result<T, any Error>
        do {
            result = .success(try await body())
        } catch {
            result = .failure(error)
        }
        end.yield()
        try await service.value
        return try result.get()
    }
}

/// Like a Keychain that can't be read while the device is locked.
private final class LockableCredentialStore: CredentialStore {
    let stored = InMemoryCredentialStore()
    let isLocked = Mutex(false)

    func load(for bucket: BucketID) throws -> S3Credentials? {
        if isLocked.withLock({ $0 }) {
            throw ServiceError.keychain(
                operation: "read the credentials", status: errSecInteractionNotAllowed)
        }
        return stored.load(for: bucket)
    }
    func buckets() -> [BucketID] { stored.buckets() }
    func accessKeyID(for bucket: BucketID) -> String? { stored.accessKeyID(for: bucket) }
    func save(_ credentials: S3Credentials, for bucket: BucketID) {
        stored.save(credentials, for: bucket)
    }
}

/// Holds whoever reads from it next, once.
private final class HoldingCredentialStore: CredentialStore {
    private let stored = InMemoryCredentialStore()
    private let isAsked = Mutex(false)
    private let isHolding = Mutex(false)
    private let goOn = DispatchSemaphore(value: 0)

    func load(for bucket: BucketID) -> S3Credentials? {
        let holds = isAsked.withLock { asked in
            defer { asked = false }
            return asked
        }
        if holds {
            isHolding.withLock { $0 = true }
            goOn.wait()
        }
        return stored.load(for: bucket)
    }
    func buckets() -> [BucketID] { stored.buckets() }
    func accessKeyID(for bucket: BucketID) -> String? { stored.accessKeyID(for: bucket) }
    func save(_ credentials: S3Credentials, for bucket: BucketID) { stored.save(credentials, for: bucket) }

    func whileHolding(_ body: () async throws -> Void) async throws {
        defer { goOn.signal() }
        isAsked.withLock { $0 = true }
        try await eventually { isHolding.withLock { $0 } }
        try await body()
    }
}

/// Waits until this holds, in a test with a time limit. How long that takes says nothing (`forHangs`).
/// - Parameter isTold: whether to say that the configuration changed, when the engines look for changes
///   of others.
func eventually(
    _ comment: Comment = "this never held", isTold: Bool = true,
    sourceLocation: SourceLocation = #_sourceLocation, _ condition: () async throws -> Bool
) async throws {
    do {
        while try await !condition() {
            if isTold { DarwinNotification.post(ConfigurationFile.changedNotification) }
            try await Task.sleep(for: .milliseconds(isTold ? 200 : 20))
        }
    } catch is CancellationError {
        Issue.record(comment, sourceLocation: sourceLocation)
        throw CancellationError()
    }
}

/// Waits until a graph's engine lock is free. The lock goes when the service's database is closed,
/// which can be a moment after the service has ended: a task that nobody waits for can be the
/// last to hold the store.
func untilEngineLockIsFree(
    of directory: URL, sourceLocation: SourceLocation = #_sourceLocation
) async throws {
    try await eventually("the database is closed", sourceLocation: sourceLocation) {
        try !EngineLock.isHeld(graph: directory)
    }
}

@Suite(.timeLimit(.forHangs)) struct SyncCommandTests {
    // MARK: Adding

    @Test func addsALocalGraph() async throws {
        let mac = Mac()
        let store = try await mac.create("g")
        let graph = try await store.graphID().hex
        let (status, text) = try await mac.run(["add", "g"] + mac.remote)
        #expect(status == 0)
        #expect(text == """
            Switched \(mac.path("g")) from local to synced
            If every copy of the graph's key is lost, nobody can read the bucket any more. The \
            Nodal app can show the key as a code to save
            Syncing \(mac.path("g")) (graph \(graph)) with \(mac.place)
            Once `ge sync status \(mac.path("g"))` says that everything is sent, the graph can be \
            joined on another device: ge sync join <dir> \(graph) --endpoint \
            \(mac.bucketURL.absoluteString) --bucket b --prefix p

            """)
        #expect(try await store.mode() == .synced)
        #expect(await mac.keys.items(of: GraphID(hex: graph)!).count == 1)
        #expect(try mac.configuration.load().graphs.map(\.directory) == [mac.path("g")])
        // Again, it needs no options, and keeps a pause.
        #expect(try await mac.run(["pause", "g"]).status == 0)
        let again = try await mac.run(["add", "g"])
        #expect(again.status == 0)
        #expect(!again.text.contains("Switched"))
        #expect(again.text.contains("(graph-paused)"))
        #expect(try mac.configuration.load().graphs.first?.isPaused == true)
    }

    /// Nor in what the commands and the service say. The database is for
    /// `FirstSyncTests.keyStaysSecret`: only SQLite may open its files.
    @Test func keyIsInNoFile() async throws {
        let mac = Mac()
        let store = try await mac.create("g")
        var said = try await mac.run(["add", "g"] + mac.remote).text
        try await mac.whileServing {
            try await eventually { try await store.unsentChanges().count == 0 }
            said += try await mac.run(["status"]).text
            for command in ["status", "repair", "pause", "resume"] {
                said += try await mac.run([command, "g"]).text
            }
        }
        said += mac.log
        let key = try #require(await mac.keys.items(of: store.graphID()).values.first)
        let hex = key.map { String(format: "%02x", $0) }.joined()
        let forms = [
            key, Data(hex.utf8), Data(key.base64EncodedString().utf8),
            Data(try #require(GraphKey(bytes: key)).code.utf8),
        ]
        let files = try #require(FileManager.default.enumerator(
            at: mac.root, includingPropertiesForKeys: [.isRegularFileKey]))
        var names: [String] = []
        for case let file as URL in files.allObjects
        where try file.resourceValues(forKeys: [.isRegularFileKey]).isRegularFile == true
            && !file.lastPathComponent.contains("sqlite3")
        {
            names.append(file.lastPathComponent)
            let content = try Data(contentsOf: file)
            for form in forms { #expect(content.range(of: form) == nil, "\(file.path)") }
        }
        #expect(names.contains("config.json"))
        #expect(names.contains { $0.contains("directory") })
        for form in forms { #expect(Data(said.utf8).range(of: form) == nil) }
    }

    /// A graph that is synced already goes on with the bucket that its database names. An entry
    /// with another one stays, since the database can be an old backup in its place.
    @Test func addsWithTheRecordedBucket() async throws {
        let mac = Mac()
        let store = try await mac.create("g")
        #expect(try await mac.run(["add", "g", "--region", "r"] + mac.remote).status == 0)
        try FileManager.default.copyItem(atPath: mac.path("g"), toPath: mac.path("old"))
        #expect(try await mac.run(["add", "old"]).status == 0)
        var graphs = try mac.configuration.load().graphs
        #expect(graphs.count == 2)
        #expect(graphs[0].remote == graphs[1].remote)
        #expect(graphs[1].region == "r")

        let elsewhere = try await mac.run(["add", "g", "--endpoint", mac.bucketURL.absoluteString,
            "--bucket", "c", "--prefix", "p"])
        #expect(elsewhere.text.contains("(remote-changed)"))
        #expect(!elsewhere.text.contains("n another device: "))
        // The copy "old" still syncs with the first bucket.
        #expect(elsewhere.text.contains("\(mac.path("old")) is a copy of the same graph"))
        #expect(elsewhere.text.contains("(copy-in-another-bucket)"))
        let again = try await mac.run(["add", "g"])
        #expect(again.status == 0)
        for part in [
            "(remote-changed)", "\(mac.place)", "stays as it is", "ge sync repair \(mac.path("g"))",
            "ge sync add \(mac.path("g")) --endpoint",
        ] { #expect(again.text.contains(part)) }
        // The graph isn't in that bucket.
        #expect(!again.text.contains("n another device: "))
        graphs = try mac.configuration.load().graphs
        #expect(graphs.first { $0.directory == mac.path("g") }?.bucket == "c")
        #expect(try await mac.run(["add", "old"]).text.contains("(remote-changed)") == false)

        // Without an entry too, after a move.
        let new = SyncRemote(endpoint: mac.bucketURL.absoluteString, bucket: "d", prefix: "p")
        let state = try await store.syncState()
        try await store.go(to: new, of: state.graph, key: nil, from: state.place, as: state.device)
        _ = try mac.configuration.change { $0.graphs.removeAll { $0.directory == mac.path("g") } }
        #expect(try await mac.run(["add", "g"]).status == 0)
        let entry = try mac.configuration.load().graph(directory: mac.path("g"))
        #expect(entry?.bucket == "d" && entry?.region == "auto")
    }

    @Test func addRefuses() async throws {
        let mac = Mac()
        let store = try await mac.create("g")
        try FileManager.default.createDirectory(
            at: mac.root.appending(path: "files"), withIntermediateDirectories: true)
        for (words, codes) in [
            (["add", "gone"] + mac.remote, ["(no-graph-directory)", "ge --new --sqlite", "ge sync join"]),
            (["add", "files"] + mac.remote, ["(not-a-sqlite-graph)", "ge --import-node-files"]),
            (["add", "g"], ["(needs-remote)"]),
            (["add", "g", "--endpoint", "ftp://x", "--bucket", "b", "--prefix", "p"],
             ["(invalid-endpoint)"]),
        ] {
            let (status, text) = try await mac.run(words)
            #expect(status == 1)
            #expect(text.hasPrefix("ge sync: "))
            for code in codes { #expect(text.contains(code)) }
        }
        #expect(try await store.mode() == .local)
        #expect(!FileManager.default.fileExists(atPath: mac.configuration.url.path))
    }

    /// Each way to give a graph a new place.
    @Test func refusesAPrefix() async throws {
        let mac = Mac()
        let store = try await mac.create("g")
        func expectRefusal(_ words: [String]) async throws {
            let (status, text) = try await mac.run(words + mac.remote.dropLast() + ["my graphs"])
            #expect(status == 1)
            #expect(text.contains("its part \"my graphs\" has a space"), "\(words): \(text)")
            #expect(text.hasSuffix("(invalid-prefix)\n"), "\(words): \(text)")
        }
        try await expectRefusal(["add", "g"])
        #expect(try await store.mode() == .local)
        #expect(!FileManager.default.fileExists(atPath: mac.configuration.url.path))

        #expect(try await mac.run(["add", "g"] + mac.remote).status == 0)
        let configured = try Data(contentsOf: mac.configuration.url)
        try await expectRefusal(["add", "g"])
        try await expectRefusal(["repair", "g", "--yes"])
        #expect(try await store.syncState().remote == mac.place)
        #expect(try Data(contentsOf: mac.configuration.url) == configured)
    }

    /// A graph that has such a prefix syncs there, can be given it again, and can leave it.
    @Test func goesOnUnderAnOldPrefix() async throws {
        let mac = Mac()
        let store = try await mac.create("g")
        #expect(try await mac.run(["add", "g"] + mac.remote).status == 0)
        let state = try await store.syncState()
        let old = SyncRemote(
            endpoint: mac.bucketURL.absoluteString, bucket: "b", prefix: "my graphs")
        try await store.go(to: old, of: state.graph, key: nil, from: state.place, as: state.device)
        try mac.configuration.change { $0.graphs[0].prefix = old.prefix }
        let words = mac.remote.dropLast() + [old.prefix]
        try await mac.whileServing {
            try await eventually("everything is sent") {
                let state = try await store.syncState()
                let unsent = try await store.unsentChanges().count
                return state.repair == nil && unsent == 0
            }
            for command in [["add", "g"], ["repair", "g"], ["join", "g", state.graph.hex]] {
                let (status, text) = try await mac.run(command + words)
                #expect(status == 0, "\(text)")
            }
        }
        // Only the database names it.
        try mac.configuration.change { $0.graphs = [] }
        #expect(try await mac.run(["add", "g"] + words).status == 0)
        #expect(try await store.syncState().remote == old)
        try await mac.whileServing {
            let (status, text) = try await mac.run(
                ["repair", "g", "--yes"] + mac.remote.dropLast() + ["new"])
            #expect(status == 0, "\(text)")
        }
        #expect(try await store.syncState().remote?.prefix == "new")
    }

    @Test func refusesAGraphWithoutItsDatabase() async throws {
        let mac = Mac()
        _ = try await mac.create("g")
        #expect(try await mac.run(["add", "g"] + mac.remote).status == 0)
        for name in ["graph.sqlite3", "graph.sqlite3-wal", "graph.sqlite3-shm"] {
            try? FileManager.default.removeItem(atPath: mac.path("g/\(name)"))
        }
        try Data().write(to: URL(filePath: mac.path("g/sync.lock")))
        let before = try FileManager.default.subpathsOfDirectory(atPath: mac.path("g")).sorted()
        let configured = try Data(contentsOf: mac.configuration.url)
        for words in [
            ["status", "g"], ["add", "g"], ["add", "g"] + mac.remote, ["rebuild", "g"],
            ["rebuild", "g", "--into", "new"],
        ] {
            let (status, text) = try await mac.run(words)
            #expect(status == 1, "\(words)")
            #expect(text.contains("(database-missing)"), "\(words): \(text)")
        }
        #expect(try FileManager.default.subpathsOfDirectory(atPath: mac.path("g")).sorted() == before)
        #expect(try Data(contentsOf: mac.configuration.url) == configured)
        #expect(!FileManager.default.fileExists(atPath: mac.path("new")))
    }

    @Test func aFolderWithoutPermissionIsNoGraphOfNodeFiles() async throws {
        let mac = Mac()
        _ = try await mac.create("g")
        chmod(mac.path("g"), 0)
        defer { chmod(mac.path("g"), 0o700) }
        let (status, text) = try await mac.run(["add", "g"] + mac.remote)
        #expect(status == 1)
        #expect(text.contains("there is no permission for it (errno 13)"), "\(text)")
    }

    /// The rest is tested in GraphPlacesTests.
    @Test func placesOfGraphs() async throws {
        @Sendable func inHome(_ context: inout ServiceContext) {
            context.places = GraphPlaces(home: context.workingDirectory.appending(path: "home")) {
                !$0.contains("/share")
            }
        }
        let mac = Mac(adjust: inHome), other = Mac(bucketOf: mac, adjust: inHome)
        for path in ["Library/Mobile Documents", "Documents"] {
            for root in [mac.root, other.root] {
                try FileManager.default.createDirectory(
                    at: root.appending(path: "home/\(path)"), withIntermediateDirectories: true)
            }
        }
        try FileManager.default.createSymbolicLink(
            at: mac.root.appending(path: "drive"),
            withDestinationURL: mac.root.appending(path: "home/Library/Mobile Documents"))
        let inDrive = try await mac.create("drive/g")
        let id = try await inDrive.graphID().hex
        let bucket = ["--endpoint", "https://e", "--bucket", "b", "--prefix", "p"]
        let onShare = try await mac.create("share/g")
        for (place, code) in [("drive", "target-in-icloud"), ("share", "target-on-network-drive")] {
            for words in [
                ["add", "\(place)/g"], ["join", "\(place)/new", id],
                ["join", "--merge", "\(place)/g", id],
            ] {
                let (status, text) = try await mac.run(words + bucket, answers: ["AK", "secret"])
                #expect(status == 1)
                #expect(text.contains("(\(code))"), "\(words): \(text)")
            }
            #expect(!FileManager.default.fileExists(atPath: mac.path("\(place)/new")))
        }
        #expect(try await inDrive.mode() == .local)
        #expect(try await onShare.mode() == .local)
        #expect(mac.credentials.accessKeyID(for: BucketID(endpoint: "https://e", bucket: "b")) == nil)
        #expect(!FileManager.default.fileExists(atPath: mac.configuration.url.path))

        let store = try await mac.create("home/Documents/g")
        #expect(try await mac.run(["add", "home/Documents/g"] + mac.remote).text
            .contains("(protected-folder)"))
        try await mac.whileServing {
            try await eventually { try await store.unsentChanges().count == 0 }
        }
        let graph = try await store.graphID().hex
        try await other.whileServing {
            let joined = try await other.run(["join", "home/Documents/new", graph] + mac.remote)
            #expect(joined.status == 0 && joined.text.contains("(protected-folder)"))
            let fine = try await other.run(["join", "new", graph] + mac.remote)
            #expect(!fine.text.contains("(protected-folder)"))
        }
    }

    /// A Keychain that refuses this program, as one without the entitlement: nothing changes.
    @Test func keychainRefuses() async throws {
        let keychain = FakeKeychain(failure: errSecMissingEntitlement)
        let bucket = InMemoryObjectStore()
        let mac = Mac {
            $0.bucket = { _, _ in bucket }
            $0.keys = KeychainGraphKeyStore(keychain: keychain)
            $0.credentials = KeychainCredentialStore(keychain: keychain)
        }
        let store = try await mac.create("g")
        for words in [["add", "g"] + mac.remote, ["set-credentials", "--access-key-id", "AK",
            "--endpoint", "https://e", "--bucket", "b"]] {
            let (status, text) = try await mac.run(words, answers: ["secret"])
            #expect(status == 1)
            #expect(text.contains("(keychain-group-missing, OSStatus -34018)"))
            #expect(!text.contains("secret"))
        }
        #expect(try await store.mode() == .local)
        #expect(!FileManager.default.fileExists(atPath: mac.configuration.url.path))
        try mac.configuration.change {
            $0.set(GraphConfiguration(
                directory: mac.path("g"),
                ConfiguredGraph(testGraph, remote: RemoteOptions(endpoint: "https://e", bucket: "b", prefix: "p"))))
        }
        #expect(try await mac.run(["status"]).text.contains("(keychain-group-missing"))
    }

    /// Another copy of the graph was added first.
    @Test func addsNoSecondCopy() async throws {
        let mac = Mac(), other = Mac(bucketOf: mac)
        let store = try await mac.create("g")
        try FileManager.default.copyItem(atPath: mac.path("g"), toPath: other.path("copy"))
        #expect(try await mac.run(["add", "g"] + mac.remote).status == 0)
        try await mac.whileServing {
            try await eventually { try await store.unsentChanges().count == 0 }
        }
        let (status, text) = try await other.run(["add", "copy"] + mac.remote)
        #expect(status == 1)
        #expect(text.contains("(graph-already-exists)"))
        #expect(text.contains("`ge sync join --merge \(other.path("copy")) "))
        #expect(try await other.store("copy").mode() == .local)
        #expect(!FileManager.default.fileExists(atPath: other.configuration.url.path))
    }

    /// The engine finds out that another copy was added first. The graph then merges into the one that
    /// has its place already, so only the new device tells that it is done.
    @Test func mergesWhereItIs() async throws {
        let mac = Mac(), other = Mac(bucketOf: mac)
        let store = try await mac.create("g")
        try FileManager.default.copyItem(atPath: mac.path("g"), toPath: other.path("copy"))
        #expect(try await mac.run(["add", "g"] + mac.remote).status == 0)
        try await mac.whileServing {
            try await eventually { try await store.unsentChanges().count == 0 }
        }
        let state = try await store.syncState()
        let copy = try other.store("copy")
        #expect(try await copy.switchToSynced(with: mac.place, key: try #require(state.key)))
        try other.configuration.change {
            $0.set(GraphConfiguration(
                directory: other.path("copy"),
                ConfiguredGraph(state.graph, remote: try mac.configuration.load().graphs[0].remote)))
        }
        try await other.whileServing {
            try await eventually {
                try await copy.syncState().lastError?.contains("(graph-already-exists)") == true
            }
        }
        let words = ["join", "--merge", "copy", state.graph.hex, "--yes"] + mac.remote
        let (status, text) = try await other.run(words)
        #expect(status == 0 && !text.contains("Merged"), "\(text)")
        #expect(text.contains("The merge goes on when it does"), "\(text)")
        #expect(try other.configuration.load().graphs[0].origin != nil)
        try await other.whileServing {
            try await eventually { try await copy.unsentChanges().count == 0 }
        }
        #expect(try await copy.syncState().isFirstSyncPending == false)
    }

    // MARK: Credentials

    @Test func credentials() async throws {
        let bucket = InMemoryObjectStore()
        let mac = Mac { $0.bucket = { _, credentials in
            _ = try credentials()
            return bucket
        } }
        let remote = ["--endpoint", "https://e.example", "--bucket", "b", "--prefix", "p"]
        for name in ["one", "two"] { _ = try await mac.create(name) }
        let first = try await mac.run(["add", "one"] + remote)
        #expect(first.status == 0)
        #expect(first.text.contains("warning: No credentials for bucket b are stored on this Mac"))
        #expect(first.text.contains("(no-credentials)"))
        let second = try await mac.run(["add", "two"] + remote, answers: ["AK", "s3cr3t"])
        #expect(second.status == 0)
        #expect(second.text.hasPrefix("""
            No credentials for bucket b are stored on this Mac yet.
            Stored the credentials AK for bucket b in the Keychain
            Switched \(mac.path("two")) from local to synced

            """), "\(second.text)")
        #expect(mac.credentials.load(for: BucketID(endpoint: "https://e.example", bucket: "b"))
            == S3Credentials(accessKeyID: "AK", secretAccessKey: "s3cr3t"))
        #expect(!second.text.contains("s3cr3t"))
        let status = try await mac.run(["status"]).text
        #expect(status
            .contains("Credentials for bucket b at https://e.example: stored for AK\n"))
        #expect(!status.contains("s3cr3t"))

        #expect(try await mac.run(["set-credentials"]).text.contains("(access-key-id-needed)"))
        #expect(try await mac.run(["set-credentials"], answers: [""]).text
            .contains("(empty-access-key-id)"))
        #expect(try await mac.run(["set-credentials"], answers: ["A", ""]).text
            .contains("(empty-secret)"))
    }

    static let azure = ["--endpoint", "https://account.blob.core.windows.net", "--bucket", "graphs"]
    static let sas = "sv=2024-11-04&si=mac-2026-12&sr=c&spr=https&sig=FAKE%2Bfake%2F%3D"

    /// On Azure, only the SAS is asked for, in any of its forms, also without a terminal.
    @Test func credentialsOfAzure() async throws {
        let container = InMemoryObjectStore(), mac = Mac { $0.bucket = { _, _ in container } }
        let bucket = BucketID(endpoint: Self.azure[1], bucket: "graphs")
        let expected = S3Credentials(
            accessKeyID: "mac-2026-12",
            secretAccessKey: "si=mac-2026-12&sig=FAKE%2Bfake%2F%3D&spr=https&sr=c&sv=2024-11-04")
        for (words, answer) in [
            ([], Self.sas), ([], "?\(Self.sas)\n"), (["--access-key-id", "mac-2026-12"], Self.sas),
            ([], "https://account.blob.core.windows.net/graphs?\(Self.sas)"),
        ] {
            mac.credentials.delete(for: bucket)
            #expect(try await mac.run(["set-credentials"] + Self.azure + words, answers: [answer]).text
                == "Stored the credentials mac-2026-12 for bucket graphs in the Keychain\n")
            #expect(mac.credentials.load(for: bucket) == expected)
        }
        #expect(try await mac.run(["set-credentials"] + Self.azure).text.contains("(empty-secret)"))
        for (words, answer, code) in [
            ([], "secret", "(not-a-sas)"), ([], "sv=2024-11-04&sr=c&sig=FAKE", "(sas-without-policy)"),
            ([], "https://other.blob.core.windows.net/graphs?\(Self.sas)", "(sas-for-another-container)"),
            (["--access-key-id", "mac"], Self.sas, "(sas-of-another-policy)"),
            (["--access-key-id", Self.sas], Self.sas, "(secret-as-access-key-id)"),
            (["--access-key-id", "FAKE/fake+x="], Self.sas, "(secret-as-access-key-id)"),
        ] {
            let (status, text) = try await mac.run(
                ["set-credentials"] + Self.azure + words, answers: [answer])
            #expect(status == 1)
            #expect(text.contains(code))
            #expect(!text.contains("FAKE"))
        }
        #expect(mac.credentials.load(for: bucket) == expected)
    }

    /// A SAS in the wrong place is refused without being shown.
    @Test func neverShowsASAS() async throws {
        let mac = Mac()
        _ = try await mac.create("g")
        let url = "https://account.blob.core.windows.net/graphs?\(Self.sas)"
        for options in [
            ["--endpoint", url, "--bucket", "graphs"], ["--endpoint=\(url)", "--bucket", "graphs"],
            ["--endpoint", String(url.dropFirst(8)), "--bucket", "graphs"],
            ["--endpoint", "https://account.blob.core.windows.net", "--bucket", "graphs?\(Self.sas)"],
            // The portal gives it without a "?".
            ["--endpoint", Self.sas, "--bucket", "graphs"], Self.azure.dropLast() + [Self.sas],
            ["--endpoint", "FAKE/fake+x=", "--bucket", "graphs"], Self.azure.dropLast() + ["FAKE/fake+x="],
        ] {
            for words in [["add", "g"], ["join", "h", String(repeating: "0", count: 32)]] {
                let text = try await mac.run(words + options + ["--prefix", "p"], answers: []).text
                #expect(text.contains("(endpoint-with-query)"))
                #expect(!text.contains("FAKE"))
            }
            let text = try await mac.run(["set-credentials"] + options, answers: [Self.sas]).text
            #expect(text.contains("(endpoint-with-query)"))
            #expect(!text.contains("FAKE"))
        }
        let text = try await mac.run(["set-credentials"] + Self.azure.dropLast() + ["FAKE/fake+x"]).text
        #expect(text.contains("(invalid-container-name)"))
        #expect(!text.contains("FAKE"))
        #expect(try mac.configuration.load().graphs.isEmpty)

        // Or someone wrote it into the file.
        let entry = GraphConfiguration(directory: mac.path("g"), ConfiguredGraph(
            testGraph, remote: RemoteOptions(endpoint: url, bucket: "graphs", prefix: "p")))
        try FileManager.default.createDirectory(
            at: mac.root.appending(path: "support"), withIntermediateDirectories: true)
        try JSONEncoder().encode(ServiceConfiguration(graphs: [entry]))
            .write(to: mac.root.appending(path: "support/config.json"))
        for words in [["status"], ["pause", "g"], ["resume", "g"], ["set-credentials"], ["add", "g"]] {
            let text = try await mac.run(words, answers: ["y"]).text
            #expect(!text.contains("FAKE"))
            #expect(text.contains("(unreadable-entry)") == ["status", "pause", "resume"].contains(words[0]))
        }
    }

    /// The other graphs go on, and `add` replaces it.
    @Test func entryThatCantBeRead() async throws {
        let mac = Mac()
        let store = try await mac.create("g")
        _ = try await mac.create("bad")
        for name in ["g", "bad"] {
            #expect(try await mac.run(["add", name] + mac.remote.dropLast() + [name]).status == 0)
        }
        typealias Object = [String: Any]
        func file() throws -> Object {
            let data = try Data(contentsOf: mac.configuration.url)
            return try JSONSerialization.jsonObject(with: data) as? Object ?? [:]
        }
        var written = try file()
        written["graphs"] = try #require(written["graphs"] as? [Object]).map {
            var entry = $0
            if (entry["directory"] as? String)?.hasSuffix("/bad") == true { entry["bucket"] = nil }
            return entry
        } + [["bucket": "x"]]
        try JSONSerialization.data(withJSONObject: written).write(to: mac.configuration.url)

        let problem = "problem: the sync configuration has an entry for this graph that can't be "
            + "read, since it has no bucket; "
        let status = try await mac.run(["status"]).text
        #expect(status.contains(problem))
        #expect(status.contains("`ge sync add \(shellQuoted(mac.path("bad")))` replaces it (unreadable-entry)"))
        #expect(status.contains("has an entry that can't be read, since it has no directory"))
        #expect(!status.contains("(not-configured)"))
        #expect(status.contains(mac.path("g")))
        #expect(try await mac.run(["status", "g"]).text.contains("(unreadable-entry)"))
        try await mac.whileServing {
            try await eventually { mac.log.contains("(unreadable-entry)") }
            try await eventually { try await GraphSyncState(of: store, nil).lastSynced != nil }
        }
        #expect(mac.log.contains("Can't read the configuration's entry for \(mac.path("bad")), since it has no bucket"))

        #expect(try await mac.run(["add", "bad"] + mac.remote.dropLast() + ["bad"]).status == 0)
        #expect(!(try await mac.run(["status"]).text.contains(problem)))
        #expect(try file()["graphs"].map { ($0 as? [Object])?.count } == 3)

        // Beside one that can be read, it still keeps the graph from syncing.
        written = try file()
        let graphs = try #require(written["graphs"] as? [Object])
        written["graphs"] = graphs + [["directory": mac.path("g"), "bucket": 1]]
        try JSONSerialization.data(withJSONObject: written).write(to: mac.configuration.url)
        let beside = try await mac.run(["status"]).text
        #expect(beside.components(separatedBy: "since it has no graph. ").count == 2)
        // The service begins with g first, so an engine of it would hold its lock long since.
        let bad = try mac.store("bad")
        for store in [store, bad] { try await store.write { _ = try $0.createNode() } }
        try await mac.whileServing {
            try await eventually { try await bad.unsentChanges().count == 0 }
            #expect(try !EngineLock.isHeld(graph: store.directory))
        }
        #expect(try await store.unsentChanges().count == 1)
    }

    /// The app shows the same line.
    @Test func statusBeginsWithOneLine() async throws {
        let mac = Mac()
        let store = try await mac.create("g")
        func firstLine() async throws -> String? {
            let lines = try await mac.run(["status", "g"]).text.components(separatedBy: "\n")
            return lines.firstIndex(of: mac.path("g")).map { lines[$0 + 1] }
        }
        #expect(try await firstLine() == "  graph id: \(store.graphID().hex)")
        #expect(try await mac.run(["add", "g"] + mac.remote).status == 0)
        try await mac.whileServing {
            try await eventually { try await firstLine() == "  Up to date, just now" }
        }
        #expect(try await firstLine() == "  Sync isn't running")
        try await store.write { _ = try $0.createNode() }
        #expect(try await firstLine() == "  Sync isn't running, 1 unsynced change")
        _ = try await mac.run(["pause", "g"])
        #expect(try await firstLine()?.contains(/^  Paused since today, \d\d:\d\d\. 1 unsynced change$/) == true)
    }

    /// Its successor doesn't stop the graph, and the command says so.
    @Test(arguments: ["add", "join", "merge"]) func replacesAnEntryThatCantBeRead(command: String) async throws {
        let mac = Mac(), other = Mac(bucketOf: mac)
        let store = try await mac.create("g")
        #expect(try await mac.run(["add", "g"] + mac.remote).status == 0)
        try await mac.whileServing {
            try await eventually { try await GraphSyncState(of: store, nil).lastSynced != nil }
        }
        let graph = try await store.graphID().hex
        _ = try await other.create("local")
        let name = command == "join" ? "new" : "local"
        try FileManager.default.createDirectory(
            at: other.configuration.url.deletingLastPathComponent(), withIntermediateDirectories: true)
        let entry: [String: Any] = [
            "directory": other.path(name), "pausedSince": "2027-01-15T08:00:00Z", "future": 1,
            "region": "eu-west-1",
        ]
        try JSONSerialization.data(withJSONObject: ["graphs": [entry]])
            .write(to: other.configuration.url)
        let words = switch command {
        case "add": ["add", name]
        case "join": ["join", name, graph]
        default: ["join", "--merge", "--yes", name, graph]
        }
        let refusal = try await other.run(words)
        #expect(refusal.status == 1 && refusal.text.contains("can't be read, since it has no graph"))
        #expect(refusal.text.contains("(needs-remote)") && !refusal.text.contains("isn't configured yet"))
        if command == "add" {
            let status = try await other.run(["status", name]).text
            #expect(status.contains("--endpoint <url> --bucket <bucket> --prefix <prefix> (and --region if"))
            #expect(try await other.run(["pause", name]).text.contains("--prefix <prefix> (and --region if"))
        }

        let remote = command == "add" ? mac.remote.dropLast() + ["q"] : mac.remote
        let (status, text) = try await other.run(words + remote)
        #expect(status == 0)
        #expect(text.contains("It had a pause, which is lost") && text.contains("(stop-lost)"))
        #expect(text.components(separatedBy: "(region-lost)").count == 2)
        let configuration = try other.configuration.load()
        #expect(configuration.unreadable.isEmpty)
        #expect(configuration.graph(directory: other.path(name))?.isPaused == false)
        #expect(try String(contentsOf: other.configuration.url, encoding: .utf8).contains("\"future\" : 1"))
        #expect(!(try await other.run(words + remote).text.contains("(stop-lost)")))
    }

    /// Of an entry that can be read and one that can't, `add` leaves one. It treats another
    /// bucket as it does without the second entry.
    @Test(arguments: [false, true]) func addLeavesOneEntry(isUnreadableFirst: Bool) async throws {
        let (mac, _) = try await configured()
        let file = mac.configuration
        func damage() throws {
            var written = try #require(
                try JSONSerialization.jsonObject(with: Data(contentsOf: file.url)) as? [String: Any])
            var graphs = try #require(written["graphs"] as? [[String: Any]])
            graphs.insert(["directory": mac.path("g"), "bucket": 1], at: isUnreadableFirst ? 0 : 1)
            written["graphs"] = graphs
            try JSONSerialization.data(withJSONObject: written).write(to: file.url)
            #expect(try file.load().unreadable.count == 1)
        }
        func expectOne(prefix: String) throws {
            let configuration = try file.load()
            #expect(configuration.unreadable.isEmpty && configuration.graphs.count == 1)
            #expect(configuration.graph(directory: mac.path("g"))?.prefix == prefix)
        }
        let elsewhere = ["add", "g"] + mac.remote.dropLast() + ["elsewhere"]
        let usual = try await mac.run(elsewhere)
        #expect(usual.text.contains("(remote-changed)"))
        #expect(try await mac.run(["add", "g"] + mac.remote).status == 0)

        // Without options, it is the bucket that the database names.
        try damage()
        let same = try await mac.run(["add", "g"])
        #expect(same.status == 0 && !same.text.contains("(remote-changed)"), "\(same.text)")
        try expectOne(prefix: "p")
        #expect(!(try await mac.run(["status", "g"]).text.contains("(unreadable-entry)")))

        try damage()
        let other = try await mac.run(elsewhere)
        #expect(other.status == usual.status && other.text == usual.text)
        try expectOne(prefix: "elsewhere")
    }

    /// The service can't reach the storage account, and says so everywhere without the SAS.
    @Test func problemsWithAzureDontShowTheSAS() async throws {
        let mac = Mac()
        let store = try await mac.create("g")
        // Nothing listens there.
        let options = ["--endpoint", "azure+http://127.0.0.1:9", "--bucket", "graphs"]
        let remote = RemoteOptions(endpoint: options[1], bucket: options[3], prefix: "p")
        let refused = try await mac.run(["set-credentials"] + options, answers: [Self.sas]).text
        #expect(refused.contains("(credentials-not-accepted)") && !refused.contains("FAKE"))
        mac.credentials.save(
            try remote.credentials(accessKeyID: nil, secret: Self.sas), for: remote.bucketID)
        let added = try await mac.run(["add", "g"] + options + ["--prefix", "p"])
        #expect(added.text.contains("(NSURLErrorDomain "))
        try await mac.whileServing {
            try await eventually { try await store.syncState().lastError?.contains("NSURLErrorDomain") == true }
        }
        let status = try await mac.run(["status"]).text
        #expect(status.contains("stored for mac-2026-12"))
        #expect(status.contains("(NSURLErrorDomain "))
        for text in [added.text, status, mac.log, try await store.syncState().lastError ?? ""] {
            #expect(!text.contains("FAKE"))
            #expect(!text.contains("sig="))
        }
    }

    /// The service has no credentials at first, and gets others later. It also records how far
    /// the clock is off.
    @Test func newCredentialsReachTheService() async throws {
        let bucket = InMemoryObjectStore()
        await bucket.setSimulatedClockOffset(90_000)
        let used = Mutex<[String]>([])
        let mac = Mac { $0.bucket = { _, credentials in
            let id = try credentials().accessKeyID
            used.withLock { $0.append(id) }
            return bucket
        } }
        let store = try await mac.create("g")
        let remote = ["--endpoint", "https://e.example", "--bucket", "b", "--prefix", "p"]
        #expect(try await mac.run(["add", "g"] + remote).status == 0)
        try await mac.whileServing {
            try await eventually { mac.log.contains("(no-credentials)") }
            _ = try await mac.run(["set-credentials", "--access-key-id", "ONE"], answers: ["x"])
            try await eventually { try await store.unsentChanges().count == 0 }
            _ = try await mac.run(["set-credentials", "--access-key-id", "TWO"], answers: ["y"])
            try await eventually { used.withLock { $0.last } == "TWO" }
            try await eventually { try EngineLock.isHeld(graph: store.directory) }
        }
        #expect(try await mac.run(["status"]).text
            .contains("problem: this device's clock is 90 s ahead of the object storage's, so edits "
                + "made here will show a wrong time (clock-offset)"))
    }

    /// Three buckets of two providers. Each takes only its own access key id.
    private final class Buckets: Sendable {
        static let ids = [
            BucketID(endpoint: "https://e", bucket: "b"): "ONE",
            BucketID(endpoint: "https://e", bucket: "c"): "TWO",
            BucketID(endpoint: "https://f", bucket: "b"): "THREE",
        ]
        struct Denied: Error {}
        private let stores = Dictionary(
            uniqueKeysWithValues: ids.keys.map { ($0, InMemoryObjectStore()) })
        /// The buckets that were opened, with the secrets.
        let opened = Mutex<[(bucket: BucketID, secret: String)]>([])
        let wasDenied = Mutex(false)

        func open(
            _ remote: RemoteOptions, _ credentials: () throws -> S3Credentials
        ) throws -> any ObjectStore {
            let bucket = BucketID(endpoint: remote.endpoint, bucket: remote.bucket)
            let given = try credentials()
            guard given.accessKeyID == Self.ids[bucket] else {
                wasDenied.withLock { $0 = true }
                throw Denied()
            }
            opened.withLock { $0.append((bucket, given.secretAccessKey)) }
            return stores[bucket]!
        }

        func secrets(_ endpoint: String, _ bucket: String) -> [String] {
            let id = BucketID(endpoint: endpoint, bucket: bucket)
            return opened.withLock { $0.filter { $0.bucket == id }.map(\.secret) }
        }
    }

    private func words(_ endpoint: String, _ bucket: String) -> [String] {
        ["--endpoint", endpoint, "--bucket", bucket, "--prefix", "p"]
    }

    /// Two buckets at one endpoint, and one of the same name at another.
    @Test func credentialsOfSeveralBuckets() async throws {
        let buckets = Buckets()
        let mac = Mac { $0.bucket = { try buckets.open($0, $1) } }
        let places = [("one", "https://e", "b"), ("two", "https://e", "c"), ("three", "https://f", "b")]
        #expect(try await mac.run(["set-credentials", "--access-key-id", "X"], answers: ["x"]).text
            .contains("No configured graph needs credentials"))
        var stores: [LogStore] = []
        for (name, endpoint, bucket) in places {
            stores.append(try await mac.create(name))
            #expect(try await mac.run(["add", name] + words(endpoint, bucket)).status == 0)
        }
        let unclear = try await mac.run(["set-credentials", "--access-key-id", "X"], answers: ["x"])
        #expect(unclear.status == 1)
        #expect(unclear.text.contains("(which-bucket)"))
        for (_, endpoint, bucket) in places {
            #expect(unclear.text.contains("\n  --endpoint \(endpoint) --bucket \(bucket)\n"))
        }
        func store(_ i: Int, _ id: String, _ secret: String) async throws {
            let (_, endpoint, bucket) = places[i]
            let set = try await mac.run(
                ["set-credentials", "--access-key-id", id, "--endpoint", endpoint, "--bucket", bucket],
                answers: [secret])
            #expect(set.text == "Stored the credentials \(id) for bucket \(bucket) in the Keychain\n")
        }
        try await mac.whileServing {
            for (i, id) in ["ONE", "TWO", "THREE"].enumerated() { try await store(i, id, "s") }
            for one in stores { try await eventually { try await one.unsentChanges().count == 0 } }
            #expect(!buckets.wasDenied.withLock { $0 })
        }
        // Each engine opens its bucket once if its credentials are there when the service starts.
        // Above, one that looked again for another bucket's could find its own before the service
        // did, which then began it again.
        buckets.opened.withLock { $0 = [] }
        try await mac.whileServing {
            try await eventually { buckets.opened.withLock { $0.count } == places.count }
            // Only the engine of that bucket gets another one.
            try await store(1, "TWO", "new")
            try await eventually { buckets.secrets("https://e", "c").last == "new" }
            try await eventually { try EngineLock.isHeld(graph: stores[1].directory) }
        }
        #expect(buckets.secrets("https://e", "b") == ["s"])
        #expect(buckets.secrets("https://f", "b") == ["s"])
        #expect(!buckets.wasDenied.withLock { $0 })
        let status = try await mac.run(["status"]).text
        #expect(status.contains("Credentials for bucket b at https://e: stored for ONE\n"))
        #expect(status.contains("Credentials for bucket c at https://e: stored for TWO\n"))
        #expect(status.contains("Credentials for bucket b at https://f: stored for THREE\n"))
    }

    /// The look into the bucket needs them, and finds what an earlier copy has put there.
    @Test func addAsksBeforeItChangesAnything() async throws {
        let bucket = InMemoryObjectStore()
        let mac = Mac { $0.bucket = { _, credentials in
            _ = try credentials()
            return bucket
        } }
        let store = try await mac.create("g")
        let graph = try await store.graphID()
        let words = ["add", "g"] + words("https://e", "b")
        for (answers, code) in [(["", ""], "(empty-access-key-id)"), (["AK", ""], "(empty-secret)")] {
            let refused = try await mac.run(words, answers: answers)
            #expect(refused.status == 1)
            #expect(refused.text.contains(code), "\(refused.text)")
        }
        try await bucket.put("p/\(graph.hex)/x", .data(Data([1])))
        let refused = try await mac.run(words, answers: ["AK", "secret"])
        #expect(refused.status == 1)
        #expect(refused.text.contains("(graph-already-exists)"), "\(refused.text)")
        #expect(try await store.mode() == .local)
        #expect(await mac.keys.items(of: graph).isEmpty)
        #expect(!FileManager.default.fileExists(atPath: mac.configuration.url.path))
    }

    /// Other programs can change the configuration while the user is asked. If it names another
    /// bucket then, that one's credentials are asked for too.
    @Test func addLooksAgainAfterItsQuestion() async throws {
        let asked = Mutex(0)
        let mac = Mac {
            $0.bucket = { _, credentials in
                _ = try credentials()
                return InMemoryObjectStore()
            }
            let configuration = $0.configuration
            $0.readSecret = { _ in
                if asked.withLock({ $0 += 1; return $0 }) == 1 {
                    // (waits for good if the command holds the lock)
                    try! configuration.change { $0.graphs[0].bucket = "c" }
                }
                return "secret"
            }
        }
        let store = try await mac.create("g")
        let remote = RemoteOptions(endpoint: "https://e", bucket: "b", prefix: "p")
        let graph = try await store.graphID()
        try mac.configuration.change {
            $0.set(GraphConfiguration(directory: mac.path("g"), ConfiguredGraph(graph, remote: remote)))
        }
        let (status, text) = try await mac.run(["add", "g"], answers: ["ONE", "TWO"])
        #expect(status == 0, "\(text)")
        for (bucket, id) in [("b", "ONE"), ("c", "TWO")] {
            #expect(mac.credentials.accessKeyID(for: BucketID(endpoint: "https://e", bucket: bucket)) == id)
        }
        #expect(text.components(separatedBy: "Switched ").count == 2)
        #expect(try await store.syncState().remote?.bucket == "c")
        #expect(try mac.configuration.load().graphs.map(\.bucket) == ["c"])
    }

    /// The look at the old bucket has the old credentials, and the rest the new ones. What the
    /// look finds is shown also with --yes.
    @Test(arguments: [("https://f", "b", "THREE"), ("https://e", "c", "TWO")])
    func movesBetweenProviders(endpoint: String, bucket: String, id: String) async throws {
        let buckets = Buckets()
        let mac = Mac { $0.bucket = { try buckets.open($0, $1) } }
        let store = try await mac.create("g")
        _ = try await mac.run(["add", "g"] + words("https://e", "b"), answers: ["ONE", "old"])
        let move = ["repair", "g", "--yes"] + words(endpoint, bucket)
        try await mac.whileServing {
            try await eventually {
                let isSent = try await store.unsentChanges().count == 0
                let state = try await store.syncState()
                return isSent && state.repair == nil
            }
            let before = try Data(contentsOf: mac.configuration.url)
            let refused = try await mac.run(move)
            #expect(refused.status == 1)
            #expect(refused.text.contains(
                "`ge sync set-credentials --endpoint \(endpoint) --bucket \(bucket)` stores them "
                    + "(no-credentials)"))
            #expect(try Data(contentsOf: mac.configuration.url) == before)
            #expect(try await store.syncState().repair == nil)

            let moved = try await mac.run(move, answers: [id, "new"])
            #expect(moved.status == 0, "\(moved.text)")
            #expect(moved.text.contains("Stored the credentials \(id) for bucket \(bucket) in "))
            #expect(moved.text.contains("This device has everything that is in https://e bucket b"))
            #expect(!moved.text.contains("(old-bucket-unread)"))
            try await eventually {
                let state = try await store.syncState()
                return state.remote?.endpoint == endpoint && state.repair == nil
            }
            #expect(try await store.unsentChanges().count == 0)
        }
        #expect(!buckets.wasDenied.withLock { $0 })
        #expect(mac.credentials.accessKeyID(for: BucketID(endpoint: "https://e", bucket: "b")) == "ONE")
    }

    /// With --yes too, the user sees what every look finds. A file that can't be read turns up
    /// between the first one and the step.
    @Test func showsEveryLook() async throws {
        let mac = Mac()
        let store = try await mac.create("g")
        _ = try await mac.run(["add", "g"] + mac.remote)
        try await mac.whileServing {
            try await eventually {
                let isSent = try await store.unsentChanges().count == 0
                let state = try await store.syncState()
                return isSent && state.repair == nil
            }
            let content = try store.content(Data(repeating: 7, count: 60_000))
            let file = store.blobs.url(for: try #require(content.hash)).path
            chmod(file, 0)
            let move = mac.remote.dropLast() + ["new"]
            // A look can take long, and nobody could answer after it.
            let unasked = try await mac.run(["repair", "g"] + move)
            #expect(unasked.status == 1 && unasked.text.contains("(needs-confirmation)"))
            #expect(!unasked.text.contains("Looking whether"), "\(unasked.text)")
            let looks = Mutex(0)
            let moved = try await mac.run(["repair", "g", "--yes"] + move) { text in
                guard text.contains("What the graph's other devices")
                    || text.contains("This device has everything")
                    || text.contains("What stays behind") else { return }
                let look = looks.withLock { $0 += 1; return $0 }
                // The second one has shown it, and the repair can send it.
                if look > 1 { chmod(file, 0o644); return }
                let written = DispatchSemaphore(value: 0)
                Task.detached {
                    defer { written.signal() }
                    do {
                        try await store.write { _ = try $0.setData(content, of: try $0.createNode()) }
                    } catch { Issue.record(error) }
                }
                written.wait()
            }
            #expect(moved.status == 0, "\(moved.text)")
            #expect(looks.withLock { $0 } == 2)
            let parts = moved.text.components(separatedBy: "(look-again)")
            try #require(parts.count == 2, "\(moved.text)")
            #expect(parts[0].contains("This device has everything that is in"))
            #expect(!parts[0].contains("(file-missing)"))
            #expect(parts[1].contains("(file-missing)"))
            #expect(parts[1].contains("What stays behind may be lost to the graph."))
        }
        #expect(try await store.syncState().remote?.prefix == "new")
    }

    /// Without a terminal, whoever has to read the bucket first refuses and changes nothing.
    /// On one, it asks.
    @Test func commandsThatNeedCredentials() async throws {
        let buckets = Buckets()
        let mac = Mac { $0.bucket = { try buckets.open($0, $1) } }
        let store = try await mac.create("g"), target = try await mac.create("t")
        let id = try await target.graphID().hex
        for words in [["join", "new", id], ["join", "--merge", "--yes", "g", id]] {
            let refused = try await mac.run(words + self.words("https://e", "b"))
            #expect(refused.status == 1)
            #expect(refused.text.contains("--endpoint https://e --bucket b` stores them (no-credentials)"))
        }
        #expect(!FileManager.default.fileExists(atPath: mac.path("new")))
        #expect(!FileManager.default.fileExists(atPath: mac.configuration.url.path))
        #expect(try await store.mode() == .local)

        _ = try await mac.run(["add", "t"] + words("https://e", "b"), answers: ["ONE", "s"])
        try await mac.whileServing {
            try await eventually { try await target.unsentChanges().count == 0 }
            let other = BucketID(endpoint: "https://e", bucket: "b")
            for words in [["join", "new", id], ["join", "--merge", "--yes", "g", id]] {
                mac.credentials.delete(for: other)
                let asked = try await mac.run(
                    words + self.words("https://e", "b"), answers: ["ONE", "s"])
                #expect(asked.status == 0, "\(asked.text)")
                #expect(asked.text.hasPrefix("No credentials for bucket b are stored on this Mac yet."))
            }
        }
        #expect(try await store.graphID().hex == id)
        // One that is paused is refused before it asks.
        _ = try await mac.run(["pause", "g"])
        let paused = try await mac.run(
            ["join", "--merge", "g", id] + words("https://f", "b"), answers: ["THREE", "s"])
        #expect(paused.text.contains("(graph-paused)"))
        #expect(!paused.text.contains("No credentials"))
    }

    // MARK: Fields of a newer version

    /// Every command that rewrites the configuration keeps what it doesn't know.
    @Test func unknownFieldsStay() async throws {
        let mac = Mac()
        let store = try await mac.create("g"), target = try await mac.create("t")
        let id = try await target.graphID().hex
        func remote(_ prefix: String) -> [String] { mac.remote.dropLast() + [prefix] }
        for name in ["t", "g"] {
            #expect(try await mac.run(["add", name] + remote(name)).status == 0)
        }
        typealias Object = [String: Any]
        func file() throws -> Object {
            let data = try Data(contentsOf: mac.configuration.url)
            return try JSONSerialization.jsonObject(with: data) as? Object ?? [:]
        }
        let news: Object = [
            "text": "é/\"", "number": 1.5, "large": UInt64.max, "negative": -3, "yes": true,
            "nothing": NSNull(), "list": [1, "two", [false]], "object": ["bucket": "x", "deep": [:]],
        ]
        var written = try file()
        written["future"] = news
        written["graphs"] = try #require(written["graphs"] as? [Object]).map {
            $0.merging(["future": news, "directory2": "/x"]) { $1 }
        }
        try JSONSerialization.data(withJSONObject: written).write(to: mac.configuration.url)

        func check(_ words: [String], answers: [String]? = nil) async throws {
            let before = try file()["graphs"] as? [Object]
            let result = try await mac.run(words, answers: answers)
            #expect(result.status == 0, "\(result.text)")
            let now = try file(), graphs = try #require(now["graphs"] as? [Object])
            #expect(now["future"] as? NSDictionary == news as NSDictionary, "\(words)")
            #expect(graphs.count == 2)
            for graph in graphs {
                #expect(graph["future"] as? NSDictionary == news as NSDictionary, "\(words)")
                #expect(graph["directory2"] as? String == "/x", "\(words)")
            }
            if words[0] == "add" || words[0] == "pause" {
                #expect(before as NSArray? != graphs as NSArray, "it has written")
            }
        }
        try await check(["add", "g"] + remote("g") + ["--region", "eu"])
        try await check(["pause", "g"])
        try await check(["resume", "g"])
        try await check(["rebuild", "g"])
        try await mac.whileServing {
            try await eventually {
                let (one, other) = (try await store.unsentChanges(), try await target.unsentChanges())
                return one.count == 0 && other.count == 0
            }
            try await check(["repair", "g", "--yes"] + remote("moved"))
            try await check(["join", "--merge", "g", id, "--yes"] + remote("t"))
        }
        #expect(try mac.configuration.load().graph(directory: mac.path("g"))?.prefix == "t")
    }

    // MARK: Joining, and the rest with a service

    @Test func joinRefuses() async throws {
        let mac = Mac(), other = Mac(bucketOf: mac, keys: InMemoryGraphKeyStore())
        let store = try await mac.create("g")
        let graph = try await store.graphID().hex
        try await FileSystemObjectStore(directory: mac.bucketURL.appending(path: "b")).create()
        let nothing = try await other.run(["join", "new", graph] + mac.remote)
        #expect(nothing.status == 1)
        #expect(nothing.text.contains("(graph-not-found)"))
        _ = try await mac.run(["add", "g"] + mac.remote)
        try await mac.whileServing {
            try await eventually { try await store.unsentChanges().count == 0 }
        }
        #expect(try await other.run(["join", "new", graph] + mac.remote).text
            .contains("(key-not-here)"))
        #expect(try await other.run(["join", "new", graph]).text.contains("(needs-remote)"))
        #expect(!FileManager.default.fileExists(atPath: other.path("new")))
        #expect(!FileManager.default.fileExists(atPath: other.configuration.url.path))
        // What stops the graph stays.
        let mark = RecoveryMark(.rebuild)
        try mac.configuration.change { $0.graphs[0].recoveries = [mark] }
        #expect(try await mac.run(["join", "g", graph] + mac.remote).text
            .contains("is a device already of graph \(graph)"))
        #expect(try mac.configuration.load().graphs[0].recoveries == [mark])
        _ = try await mac.create("h")
        #expect(try await mac.run(["join", "h", graph] + mac.remote).text.contains("(merge-needed)"))
        #expect(try await mac.run(["join", ".", graph] + mac.remote).text
            .contains("(directory-not-empty)"))
    }

    /// As on a busy machine, the service learns of the new graph after two seconds. The command
    /// still waits for it, so that a test can look at the graph then.
    @Test func joinWaitsForASlowService() async throws {
        let mac = Mac()
        let store = try await mac.create("g")
        let other = Mac(bucketOf: mac) { context in
            let configuration = context.configuration
            context.fileChanges = { _ in AsyncStream(Void.self) { _ in } }
            context.notifications = {
                AsyncStream { news in
                    let task = Task {
                        while try configuration.load().graphs.isEmpty {
                            try await Task.sleep(for: .milliseconds(10))
                        }
                        try await Task.sleep(for: .seconds(2))
                        news.yield()
                    }
                    news.onTermination = { _ in task.cancel() }
                }
            }
        }
        _ = try await mac.run(["add", "g"] + mac.remote)
        try await mac.whileServing {
            try await eventually { try await store.unsentChanges().count == 0 }
        }
        let graph = try await store.graphID().hex
        let joined = try await other.whileServing {
            try await other.run(["join", "g", graph] + mac.remote)
        }
        #expect(joined.status == 0 && joined.text.contains("is complete"), "\(joined.text)")
        #expect(try await other.store("g").nodes() == store.nodes())
    }

    /// One file can't be read, so the change that names it isn't sent, as during a long upload.
    @Test func joinBeforeTheGraphIsSent() async throws {
        let mac = Mac(), other = Mac(bucketOf: mac)
        let store = try LogStore.create(
            at: mac.root.appending(path: "g", directoryHint: .isDirectory), options: .test)
        let content = try store.content(Data(repeating: 7, count: 60_000))
        try await store.write { _ = try $0.setData(content, of: try $0.createNode()) }
        let file = store.blobs.url(for: try #require(content.hash))
        try FileManager.default.setAttributes([.posixPermissions: 0], ofItemAtPath: file.path)
        let graph = try await store.graphID().hex
        _ = try await mac.run(["add", "g"] + mac.remote)
        try await mac.whileServing {
            try await eventually { try await !store.devices().isEmpty }
            try await other.whileServing {
                let join = try await other.run(["join", "g", graph] + mac.remote)
                #expect(join.status == 0)
                let awaited = """
                    If the graph isn't new, its files go first, which can take long. ge sync status on \
                    the device that sends them says when everything is sent. What is missing then \
                    appears here by itself
                    """
                #expect(join.text.hasSuffix(
                    "No other device has sent anything of this graph yet. \(awaited)\n"), "\(join.text)")
                #expect(!join.text.contains("is complete"))
                func status() async throws -> [String] {
                    try await other.run(["status", "g"]).text.components(separatedBy: "\n  ")
                }
                try await eventually {
                    try await status().contains("No other device has sent anything of this graph yet")
                }
                #expect(try await status().contains(awaited))

                try FileManager.default.setAttributes([.posixPermissions: 0o600], ofItemAtPath: file.path)
                _ = try await mac.run(["repair", "g"])
                try await eventually { try await status().contains { $0.hasPrefix("Up to date") } }
                #expect(try await other.store("g").nodes() == store.nodes())
                #expect(try await !status().contains(awaited))
            }
        }
        #expect(try await mac.run(["add", "g"]).text.contains("\nOn another device: ge sync join <dir> "))
    }

    @Test func twoMacsSync() async throws {
        let mac = Mac(), other = Mac(bucketOf: mac)
        let store = try await mac.create("g")
        let graph = try await store.graphID().hex
        _ = try await mac.run(["add", "g"] + mac.remote)
        try await mac.whileServing {
            try await eventually { try await store.unsentChanges().count == 0 }
            // Without a service there, the command ends, and the join goes on later.
            let join = try await other.run(["join", "g", graph] + mac.remote)
            #expect(join.status == 0)
            #expect(join.text.contains("Created \(other.path("g")) as a new device of graph"))
            #expect(join.text.contains("(sync-service-not-running)"))
            #expect(try await other.run(["repair", "g"]).text.contains("(graph-in-maintenance"))
            try await other.whileServing {
                let again = try await other.run(["join", "g", graph])
                #expect(again.status == 0)
                #expect(again.text.contains("is complete"))
                let copy = try other.store("g")
                #expect(try await copy.nodes() == store.nodes())
                try await copy.write { _ = try $0.createNode() }
                try await eventually { try await copy.nodes() == store.nodes() }

                let repair = try await mac.run(["repair", "g"])
                #expect(repair.status == 0)
                #expect(repair.text.contains("The bucket lacked nothing that this device holds."))
                try await eventually {
                    let text = try await mac.run(["status"]).text
                    return text.components(separatedBy: ": synced ").count == 3
                        && !text.contains(", behind") && !text.contains("up to date")
                }
                let status = try await mac.run(["status", "g"])
                #expect(status.status == 0)
                for line in [
                    "bucket: \(mac.place)", "graph id: \(graph)", "engine: running", "log: 2 changes, ",
                    "the bucket lacked no change on ", " (this device): synced ", "everything is sent",
                ] { #expect(status.text.contains(line), "\(status.text)") }

                try await pauseAndRebuild(mac, store)
            }
            // The other Mac doesn't sync any more.
            try await store.write { _ = try $0.createNode() }
            try await eventually { try await mac.run(["status"]).text.contains(", behind") }
        }
        try await untilEngineLockIsFree(of: store.directory)
        let status = try await mac.run(["status"]).text
        #expect(status.contains("engine: not running"))
        #expect(try await mac.run(["repair", "g"]).status == 0)
        #expect(try await store.syncState().repair != nil)
        // Of a repair without an engine, nobody knows yet whether the bucket has everything.
        let repairing = try await mac.run(["status", "g"]).text
        #expect(!repairing.contains("everything is sent"), "\(repairing)")
        #expect(repairing.contains("(this device): synced"))
    }

    /// The bucket and this device lacked a file, which is here again. Until it is uploaded, this
    /// can be its only copy, and no change is marked as not sent for it.
    @Test func statusOfAFileThatTurnedUp() async throws {
        let mac = Mac()
        let store = try await mac.create("g")
        let content = try store.content(Data(repeating: 7, count: 60_000))
        try await store.write { _ = try $0.setData(content, of: try $0.createNode()) }
        _ = try await mac.run(["add", "g"] + mac.remote)
        try await mac.whileServing {
            try await eventually {
                let isRepaired = try await store.syncState().repair == nil
                return try await store.unsentChanges().count == 0 && isRepaired
            }
        }
        #expect(try await mac.run(["status", "g"]).text.contains("everything is sent"))
        let own = try #require(try await store.devices().first)
        try await store.recordSent(
            [], in: own, after: own.count, missing: [try #require(content.hash)])
        let status = try await mac.run(["status", "g"]).text
        #expect(!status.contains("everything is sent"), "\(status)")
        #expect(status.contains(", 1 file that the bucket lacked not sent"), "\(status)")
        #expect(status.contains("not sent: 1 file that the bucket lacked\n"), "\(status)")
    }

    /// The file isn't here, so its change waits and the others go.
    @Test func statusOfAChangeThatWaitsForItsFile() async throws {
        let mac = Mac()
        let store = try await mac.create("g")
        let content = try store.content(Data(repeating: 7, count: 60_000))
        try await store.write { _ = try $0.setData(content, of: try $0.createNode()) }
        _ = try await mac.run(["add", "g"] + mac.remote)
        let status = try await mac.run(["status", "g"]).text
        #expect(
            status.contains("not sent: 2 changes, of which 1 with files to send first\n"),
            "\(status)")
    }

    private func pauseAndRebuild(_ mac: Mac, _ store: LogStore) async throws {
        let pause = try await mac.run(["pause", "g"])
        #expect(pause.status == 0)
        #expect(try !EngineLock.isHeld(graph: store.directory))
        #expect(try await mac.run(["pause", "g"]).text.contains("is paused already, since 20"))
        #expect(try await mac.run(["status"]).text.contains("paused since 20"))
        let repair = try await mac.run(["repair", "g"])
        #expect(repair.status == 1)
        #expect(repair.text.contains("(graph-paused)"))
        // A rebuild leaves the pause of the user alone.
        let paused = try await mac.run(["rebuild", "g"])
        #expect(paused.status == 0)
        #expect(paused.text.contains("(graph-paused)"))
        #expect(try mac.configuration.load().graphs.first?.isPaused == true)
        #expect(try await mac.run(["resume", "g"]).text == "Resumed syncing \(mac.path("g"))\n")
        #expect(try await mac.run(["resume", "g"]).text.contains("isn't paused"))
        try await eventually { try EngineLock.isHeld(graph: store.directory) }

        let nodes = try await store.nodes()
        let rebuild = try await mac.run(["rebuild", "g"])
        #expect(rebuild.status == 0)
        #expect(rebuild.text.hasSuffix("Rebuilt \(mac.path("g"))\n"))
        #expect(try await store.nodes() == nodes)
        #expect(try mac.configuration.load().graphs.first?.isPaused == false)
        try await eventually { try EngineLock.isHeld(graph: store.directory) }
    }

    @Test func rebuildsALocalGraph() async throws {
        let mac = Mac()
        let store = try await mac.create("g")
        let nodes = try await store.nodes()
        #expect(try await mac.run(["rebuild", "g"]).status == 0)
        #expect(try await store.nodes() == nodes)
        #expect(try !EngineLock.isHeld(graph: store.directory))
        #expect(!FileManager.default.fileExists(atPath: mac.configuration.url.path))
    }

    /// The rebuild has worked, and yet the graph isn't what it was.
    @Test func rebuildSaysThatChangesAreLost() async throws {
        let mac = Mac()
        let store = try await mac.create("g")
        try await store.loseChanges()
        let (status, text) = try await mac.run(["rebuild", "g"])
        #expect(status == 0)
        #expect(
            text.hasSuffix("Rebuilt \(mac.path("g"))\nBut \(LogStore.lostChanges)\n"), "\(text)")
    }

    /// The service doesn't let go of the graph, so the entry is as it was.
    @Test func rebuildGivesUp() async throws {
        let mac = Mac { $0.lockPatience = .milliseconds(200) }
        let store = try await mac.create("g")
        _ = try await mac.run(["add", "g"] + mac.remote)
        let lock = try #require(try await EngineLock.tryAcquire(graph: store.directory))
        let (status, text) = try await mac.run(["rebuild", "g"])
        #expect(status == 1)
        #expect(text.contains("Waiting until no other program syncs or changes \(mac.path("g"))…"))
        #expect(text.contains("(sync-service-busy)"))
        #expect(try mac.configuration.load().graphs.first?.graph.isStopped == false)
        let pause = try await mac.run(["pause", "g"])
        #expect(pause.status == 1)
        #expect(
            pause.text.contains("so something may still be syncing it. The graph stays paused"),
            "\(pause.text)")
        #expect(pause.text.contains("(sync-service-busy)"))
        #expect(try mac.configuration.load().graphs.first?.isPaused == true)
        withExtendedLifetime(lock) {}
    }

    /// An engine can outlive its entry for a moment. A pause that said at once that nothing syncs
    /// the graph would let the user move the directory under it.
    @Test func pauseWithoutAnEntryWaitsForTheEngine() async throws {
        let mac = Mac { $0.lockPatience = .milliseconds(200) }
        let store = try await mac.create("g")
        let file = EngineLock.url(forGraph: store.directory).path
        let never = try await mac.run(["pause", "g"])
        #expect(never.status == 1 && never.text.contains("(not-configured)"), "\(never.text)")
        #expect(!FileManager.default.fileExists(atPath: file))
        var lock = try await EngineLock.tryAcquire(graph: store.directory)
        #expect(lock != nil)
        let busy = try await mac.run(["pause", "g"])
        #expect(busy.status == 1 && busy.text.contains("(sync-service-busy)"), "\(busy.text)")
        #expect(!busy.text.contains("(not-configured)"), "\(busy.text)")
        lock = nil
        let free = try await mac.run(["pause", "g"])
        #expect(free.status == 1 && free.text.contains("(not-configured)"), "\(free.text)")
    }

    // MARK: Pauses and marks

    /// A graph that is configured and hasn't been synced, whose lock the test has. `others`
    /// runs once the command waits for that, before the lock is free.
    private func whileWaiting(
        _ mac: Mac, _ words: [String], _ others: @escaping @Sendable () throws -> Void
    ) async throws -> (status: Int32, text: String) {
        let lock = Mutex(try await EngineLock.tryAcquire(graph: try mac.store("g").directory))
        try #require(lock.withLock { $0 != nil })
        return try await mac.run(words) { text in
            guard text.contains("Waiting until no other program syncs or changes") else { return }
            do { try others() } catch { Issue.record(error) }
            lock.withLock { $0 = nil }
        }
    }

    private func configured(
        adjust: @escaping @Sendable (inout ServiceContext) -> Void = { _ in }
    ) async throws -> (Mac, LogStore) {
        let mac = Mac(adjust: adjust)
        let store = try await mac.create("g")
        #expect(try await mac.run(["add", "g"] + mac.remote).status == 0)
        return (mac, store)
    }

    /// The rebuild is done, and the graph stays paused.
    @Test func pausedWhileARebuildWaits() async throws {
        let (mac, _) = try await configured()
        let (status, text) = try await whileWaiting(mac, ["rebuild", "g"]) {
            try mac.configuration.change {
                #expect($0.graphs[0].recoveries.map(\.kind) == [.rebuild])
                $0.graphs[0].pausedSince = .now
            }
        }
        #expect(status == 0, "\(text)")
        #expect(text.contains("Rebuilt \(mac.path("g"))\nSyncing \(mac.path("g")) is paused. "))
        #expect(try mac.configuration.load().graphs[0].isPaused)
        #expect(try mac.configuration.load().graphs[0].recoveries.isEmpty)
    }

    /// `pause` doesn't say that the graph is paused when it isn't any more.
    @Test func resumedWhileAPauseWaits() async throws {
        let (mac, _) = try await configured()
        let (status, text) = try await whileWaiting(mac, ["pause", "g"]) {
            try mac.configuration.change { $0.graphs[0].pausedSince = nil }
        }
        #expect(status == 1)
        #expect(text.contains("(pause-ended)"), "\(text)")
        #expect(!text.contains(" is paused."))
        #expect(try !mac.configuration.load().graphs[0].isPaused)
    }

    /// A recovery was interrupted. Everything that needs an engine refuses and names the way
    /// out, and a rebuild, which needs none, says why the graph still doesn't sync.
    @Test func interruptedRecovery() async throws {
        let (mac, store) = try await configured()
        let id = GraphID.random().hex
        try await store.record(DeviceRecord(
            device: .random(), name: "Phone", program: "", count: 0, lastIDs: [], seen: 0))
        let mark = RecoveryMark(.move, since: Date(timeIntervalSince1970: 1_800_000_000))
        try mac.configuration.change { $0.graphs[0].recoveries = [mark] }
        let other = Array(mac.remote.dropLast()) + ["new"]
        for words in [
            ["repair", "g"], ["repair", "g", "--yes"] + other, ["join", "--merge", "g", id, "--yes"],
            ["retire", "g"], ["retire", "g", "Phone", "--yes"], ["rejoin", "g"],
        ] {
            let (status, text) = try await mac.run(words)
            #expect(status == 1)
            #expect(text.contains("a move that began on 2027-01-1"), "\(text)")
            #expect(text.contains("`ge sync resume \(mac.path("g"))`"))
            #expect(text.contains("(recovery-unfinished)"))
        }
        let status = try await mac.run(["status", "g"]).text
        #expect(status.contains("a move that began on 2027-01-1"), "\(status)")
        #expect(status.contains("`ge sync resume \(mac.path("g"))` starts syncing again"))
        #expect(!status.contains("paused since"))

        for words in [["rebuild", "g"], ["add", "g"] + mac.remote] {
            let (status, text) = try await mac.run(words)
            #expect(status == 0)
            #expect(text.contains("(recovery-unfinished)"), "\(text)")
            #expect(try mac.configuration.load().graphs[0].recoveries == [mark])
        }
        try mac.configuration.change { $0.graphs[0].pausedSince = .now }
        #expect(try await mac.run(["resume", "g"]).text == "Resumed syncing \(mac.path("g"))\n")
        #expect(try mac.configuration.load().graphs[0].graph.isStopped == false)
    }

    /// No engine runs for an entry with a mark, also of a kind that only a newer version knows, and
    /// one does once the mark is gone.
    @Test(arguments: ["rebuild", "polish"]) func serviceFollowsMarks(kind: String) async throws {
        let (mac, store) = try await configured()
        try await mac.whileServing {
            // It has the lock a moment before, and then reads the configuration again.
            try await eventually { mac.log.contains("Syncing \(mac.path("g"))\n") }
            try mac.configuration.change {
                $0.graphs[0].recoveries = [RecoveryMark(.init(rawValue: kind))]
            }
            try await eventually { try !EngineLock.isHeld(graph: store.directory) }
            // The engine of this one says when the service has read the mark.
            _ = try await mac.create("h")
            _ = try await mac.run(["add", "h"] + mac.remote)
            try await eventually { mac.log.contains("Syncing \(mac.path("h"))\n") }
            #expect(try !EngineLock.isHeld(graph: store.directory))
            #expect(mac.log.components(separatedBy: "Syncing \(mac.path("g"))\n").count == 2)
            #expect(try await mac.run(["resume", "g"]).status == 0)
            try await eventually { try EngineLock.isHeld(graph: store.directory) }
        }
    }

    /// What was asked of the engine goes on once the graph syncs again, and the command says
    /// what that takes.
    @Test(arguments: [false, true]) func stoppedDuringARepair(isPaused: Bool) async throws {
        let (mac, store) = try await configured()
        let lock = Mutex(try await EngineLock.tryAcquire(graph: store.directory))
        let (status, text) = try await mac.run(["repair", "g"]) { text in
            guard text.contains("Reading what the bucket holds") else { return }
            do {
                try mac.configuration.change {
                    if isPaused {
                        $0.graphs[0].pausedSince = .now
                    } else {
                        $0.graphs[0].recoveries = [RecoveryMark(.rebuild)]
                    }
                }
            } catch { Issue.record(error) }
            lock.withLock { $0 = nil }
        }
        #expect(status == 0)
        #expect(text.contains(isPaused ? "(graph-paused)" : "(recovery-unfinished)"), "\(text)")
        #expect(text.contains("The repair goes on after that"))
        #expect(!text.contains("(sync-service-not-running)"))
    }

    /// Interrupted while it waits, a rebuild has changed nothing. If the mark can't be removed
    /// then, the user learns that rather than the interruption.
    @Test(arguments: [false, true]) func interruptedRebuild(isStuck: Bool) async throws {
        let (mac, store) = try await configured()
        let support = mac.configuration.url.deletingLastPathComponent().path
        let lock = try #require(try await EngineLock.tryAcquire(graph: store.directory))
        let (waits, wait) = AsyncStream.makeStream(of: Void.self)
        let command = Task {
            try await mac.run(["rebuild", "g"]) { text in
                if text.contains("Waiting until") { wait.yield() }
            }
        }
        for await _ in waits { break }
        if isStuck { chmod(support, 0o500) }
        command.cancel()
        let (status, text) = try await command.value
        chmod(support, 0o700)
        withExtendedLifetime(lock) {}
        #expect(status == (isStuck ? 1 : 130))
        if isStuck {
            #expect(text.contains("The rebuild failed: "), "\(text)")
            #expect(text.contains("The graph still doesn't sync, "))
            #expect(text.contains("`ge sync resume \(mac.path("g"))` starts it again (still-paused)"))
        } else {
            #expect(text.contains("Interrupted. Nothing was changed (interrupted)"), "\(text)")
        }
        #expect(try mac.configuration.load().graphs[0].recoveries.count == (isStuck ? 1 : 0))
        #expect(try await store.syncState().maintenance == nil)
    }

    // MARK: Another bucket

    @Test func repairAsksAboutAnotherBucket() async throws {
        let mac = Mac()
        let store = try await mac.create("g")
        _ = try await mac.run(["add", "g"] + mac.remote)
        let new = Array(mac.remote.dropLast()) + ["new"]
        let add = try await mac.run(["add", "g"] + new)
        #expect(add.status == 0)
        #expect(add.text.contains("(remote-changed)"))
        #expect(add.text.contains("ge sync repair with the new bucket options"))
        // The bucket that the graph hasn't left.
        let corrected = try await mac.run(["repair", "g", "--yes"] + mac.remote)
        #expect(corrected.status == 1)
        #expect(corrected.text.contains("syncs with \(mac.place), but its configuration names"))
        #expect(corrected.text.contains("`ge sync add \(mac.path("g")) --endpoint"))
        #expect(corrected.text.hasSuffix("(remote-changed)\n"))
        let refused = try await mac.run(["repair", "g"])
        #expect(refused.status == 1)
        for part in [
            "syncs with \(mac.place), and its configuration names",
            "`ge sync add \(shellQuoted(mac.path("g"))) \(mac.remote.joined(separator: " "))`\n",
            "`ge sync repair \(shellQuoted(mac.path("g"))) \(new.joined(separator: " "))`\n",
            "Add --region to the first if", "(needs-confirmation)",
        ] { #expect(refused.text.contains(part), "\(refused.text)") }
        let declined = try await mac.run(["repair", "g"], answers: ["n"])
        #expect(declined.status == 1)
        #expect(declined.text.hasSuffix("Nothing was changed (declined)\n"))
        #expect(try await store.syncState().remote == mac.place)
        #expect(try mac.configuration.load().graphs[0].origin == nil)
        try await mac.whileServing {
            let agreed = try await mac.run(["repair", "g", "--yes"])
            #expect(agreed.status == 0, "\(agreed.text)")
        }
        #expect(try await store.syncState().remote?.prefix == "new")
    }

    /// After a merge on another device, a repair would put this copy beside the merged graph.
    @Test func repairNamesOtherGraphsInTheNewBucket() async throws {
        let isOffline = Mutex(false)
        let mac = Mac {
            $0.bucket = { remote, credentials in
                if isOffline.withLock({ $0 }) { throw URLError(.notConnectedToInternet) }
                return try remote.objectStore(credentials: credentials)
            }
        }
        let new = Array(mac.remote.dropLast()) + ["new"]
        let target = try await mac.create("target")
        let store = try await mac.create("g")
        _ = try await mac.run(["add", "target"] + new)
        _ = try await mac.run(["add", "g"] + mac.remote)
        try await mac.whileServing {
            try await eventually { try await !target.syncState().isFirstSyncPending }
            try await eventually { try await !store.syncState().isFirstSyncPending }
        }
        _ = try await mac.run(["add", "g"] + new)
        let id = try await target.graphID().hex
        let asked = try await mac.run(["repair", "g"], answers: ["n"])
        #expect(asked.status == 1)
        let merge = "ge sync join --merge \(shellQuoted(mac.path("g"))) \(id) "
        let found = try #require(asked.text.range(of: "but another one: \(id). "), "\(asked.text)")
        #expect(asked.text.contains(merge + new.joined(separator: " ")), "\(asked.text)")
        let moves = try #require(asked.text.range(of: "The repair moves the graph there"))
        #expect(found.lowerBound < moves.lowerBound)

        isOffline.withLock { $0 = true }
        let offline = try await mac.run(["repair", "g", "--yes"])
        #expect(offline.status == 1)
        #expect(offline.text.contains("-1009"), "\(offline.text)")
        #expect(try mac.configuration.load().graph(directory: mac.path("g"))?.origin == nil)
        #expect(try await store.syncState().remote == mac.place)
    }

    /// The engine has said that the configuration names another bucket, and how to go there. While
    /// that is done, it is no problem any more.
    @Test func moveIsNoProblemOfItself() async throws {
        let mac = Mac()
        let store = try await mac.create("g")
        _ = try await mac.run(["add", "g"] + mac.remote)
        try await mac.whileServing {
            try await eventually { try await !store.syncState().isFirstSyncPending }
            _ = try await mac.run(["add", "g"] + mac.remote.dropLast() + ["new"])
            try await eventually {
                try await store.syncState().lastError?.contains("(remote-changed)") == true
            }
        }
        let repair = try await mac.run(["repair", "g", "--yes"])
        #expect(repair.status == 0)
        #expect(repair.text.contains("The move goes on when it does"), "\(repair.text)")
        let status = try await mac.run(["status", "g"]).text
        #expect(status.contains("(move-pending)"), "\(status)")
        for text in [repair.text, status] { #expect(!text.contains("(remote-changed)"), "\(text)") }
        try await mac.whileServing {
            try await eventually { try await store.syncState().remote?.prefix == "new" }
            try await eventually { try await store.syncState().repair == nil }
        }
        #expect(try await store.syncState().lastError == nil)
        #expect(!(try await mac.run(["status", "g"]).text.contains("(move-pending)")))
    }

    /// Another program changes the entry after the command has read it. Nothing is asked for then.
    @Test(arguments: ["entry", "mark", "move"]) func movedBeforeTheRequest(what: String) async throws {
        let (mac, store) = try await configured()
        let version = try await store.syncState().version
        // The command warns after it has read the entry.
        let (status, text) = try await mac.run(["repair", "g"] + mac.remote + ["--region", "eu"]) {
            guard $0.contains("(region-ignored)") else { return }
            do {
                try mac.configuration.change {
                    let place = $0.graphs[0].graph.place
                    if what == "mark" {
                        $0.graphs[0].recoveries = [RecoveryMark(.move)]
                    } else {
                        $0.graphs[0].prefix = "new"
                    }
                    if what == "move" {
                        $0.graphs[0].origin = GraphOrigin(
                            .move, from: place, to: $0.graphs[0].graph.place, device: .random())
                    }
                }
            } catch { Issue.record(error) }
        }
        #expect(status == 1)
        let code = ["entry": "(configuration-changed)", "mark": "(recovery-unfinished)"][what]
        #expect(text.contains(code ?? "(move-pending)"), "\(text)")
        #expect(try await store.syncState().version == version)
        let add = (["add", mac.path("g")] + mac.remote + ["--region", "eu"]).joined(separator: " ")
        #expect(text.contains("`ge sync \(add)` does (region-ignored)"), "\(text)")
    }

    /// An error of the engine that stays ends the wait.
    @Test func repairStopsWaiting() async throws {
        let bucket = InMemoryObjectStore()
        let mac = Mac {
            $0.bucket = { _, _ in bucket }
            $0.patience = .milliseconds(500)
        }
        let store = try await mac.create("g")
        _ = try await mac.run(["add", "g"] + mac.remote)
        try await mac.whileServing {
            try await eventually { try await store.unsentChanges().count == 0 }
            for request in [InMemoryObjectStore.Request.list, .get, .put, .head] {
                for _ in 0..<200 { await bucket.inject(.init(request)) }
            }
            let (status, text) = try await mac.run(["repair", "g"])
            #expect(status == 1)
            #expect(text.contains("(stopped-waiting)"))
            await bucket.clearFaults()
        }
    }

    /// Whoever stops waiting would otherwise think that the repair had stopped.
    @Test func interruptedRepair() async throws {
        try await withBusyEngine { mac, store, _ in
            let (waits, wait) = AsyncStream.makeStream(of: Void.self)
            let command = Task {
                try await mac.run(["repair", "g"]) { text in
                    if text.contains("Reading what the bucket holds") { wait.yield() }
                }
            }
            for await _ in waits { break }
            command.cancel()
            let (status, text) = try await command.value
            #expect(status == 130)
            #expect(text.contains("The repair goes on when the sync service runs, and "), "\(text)")
            #expect(text.contains(
                "`ge sync status \(mac.path("g"))` shows how far it is (interrupted)"))
            #expect(try await store.syncState().repair == .reading)
        }
    }

    /// Another command holds the lock of the configuration, for another graph perhaps.
    @Test func saysThatItWaitsForAnotherCommand() async throws {
        let mac = Mac()
        _ = try await mac.create("g")
        let quick = try await mac.run(["add", "g"] + mac.remote)
        #expect(quick.status == 0 && !quick.text.contains("Waiting until another"))
        let lock = mac.configuration.url.deletingLastPathComponent()
            .appending(path: ".config.json.lock")
        let fd = open(lock.path, O_RDWR | O_CLOEXEC)
        #expect(flock(fd, LOCK_EX | LOCK_NB) == 0)
        // The other command ends once this one has said that it waits.
        let (status, text) = try await mac.run(["pause", "g"]) { _ in flock(fd, LOCK_UN) }
        close(fd)
        #expect(status == 0)
        #expect(text.hasPrefix("Waiting until another ge sync command has changed the configuration…"))
    }

    // MARK: Merging and moving

    /// Nothing changes before the checks have passed.
    @Test func mergeRefuses() async throws {
        let mac = Mac(), other = Mac(bucketOf: mac, keys: InMemoryGraphKeyStore())
        let target = try await mac.create("t"), source = try await mac.create("g")
        let id = try await target.graphID().hex
        _ = try await mac.run(["add", "t"] + mac.remote)
        try await mac.whileServing {
            try await eventually { try await target.unsentChanges().count == 0 }
        }
        let before = try await source.syncState()
        _ = try await other.create("g")
        for (mac, words, code) in [
            (mac, [GraphID.random().hex] + mac.remote, "(graph-not-found)"),
            (mac, [id], "(needs-remote)"),
            (mac, [id, "--endpoint", "ftp://x", "--bucket", "b", "--prefix", "p"], "(invalid-endpoint)"),
            (other, [id] + mac.remote, "(key-not-here)"),
        ] {
            let (status, text) = try await mac.run(["join", "--merge", "--yes", "g"] + words)
            #expect(status == 1)
            #expect(text.contains(code), "\(text)")
        }
        #expect(try await mac.run(["join", "--merge", "gone", id] + mac.remote).text
            .contains("(no-graph-directory)"))
        #expect(try await source.syncState().isPlace(of: before))
        #expect(try mac.configuration.load().graphs.count == 1)
        #expect(try await mac.run(["join", "--merge", "t", id, "--yes"] + mac.remote).text
            .contains("(already-that-graph)"))
    }

    /// Without a service, a synced graph can't be looked at, and the user can go on.
    @Test func mergesWithoutALook() async throws {
        let mac = Mac()
        let target = try await mac.create("t"), source = try await mac.create("g")
        let id = try await target.graphID()
        for (name, prefix) in [("t", "t"), ("g", "p")] {
            _ = try await mac.run(["add", name] + mac.remote.dropLast() + [prefix])
        }
        try await mac.whileServing {
            try await eventually {
                let (one, other) = (try await target.unsentChanges(), try await source.unsentChanges())
                return one.count == 0 && other.count == 0
            }
        }
        let words = ["join", "--merge", "g", id.hex] + mac.remote.dropLast() + ["t"]
        let declined = try await mac.run(words, answers: ["no"])
        #expect(declined.status == 1)
        #expect(declined.text.contains("(old-bucket-unread)"))
        #expect(try mac.configuration.load().graph(directory: mac.path("g"))?.prefix == "p")
        let old = try await source.graphID()
        let merged = try await mac.run(words, answers: ["y"])
        #expect(merged.status == 0, "\(merged.text)")
        #expect(merged.text.contains("The merge goes on when it does"), "\(merged.text)")
        #expect(!merged.text.contains("Merged"), "\(merged.text)")
        #expect(try await source.graphID() == old)
        let entry = try #require(try mac.configuration.load().graph(directory: mac.path("g")))
        #expect(entry.prefix == "t" && entry.graphID == id && entry.origin != nil)
        try await mac.whileServing {
            try await eventually { try await source.graphID() == id }
        }
        #expect(try mac.configuration.load().graph(directory: mac.path("g"))?.origin == nil)
        #expect(try mac.configuration.load().graph(directory: mac.path("g"))?.graph.isStopped == false)
    }

    /// The same graph through a symbolic link has the same entry.
    @Test func symbolicLinks() async throws {
        let mac = Mac()
        _ = try await mac.create("g")
        try FileManager.default.createSymbolicLink(
            atPath: mac.path("link"), withDestinationPath: mac.path("g"))
        #expect(try await mac.run(["add", "g"] + mac.remote).status == 0)
        #expect(try await mac.run(["pause", "link"]).status == 0)
        #expect(try await mac.run(["add", "link"]).status == 0)
        #expect(try mac.configuration.load().graphs.map(\.directory) == [mac.path("g")])
        #expect(try mac.configuration.load().graphs.first?.isPaused == true)
        #expect(mac.path("link") == mac.path("g"))
        #expect(mac.path("none/x") == mac.path("none") + "/x")

        // Entries that were made by hand become one.
        let link = mac.root.appending(path: "link").path
        try mac.configuration.change {
            var other = $0.graphs[0]
            (other.directory, other.pausedSince) = (link, nil)
            $0.graphs = [other, GraphConfiguration(directory: link + "/.", other.graph)]
        }
        #expect(try await mac.run(["pause", "g"]).status == 0)
        #expect(try mac.configuration.load().graphs.map(\.directory) == [mac.path("g")])
        #expect(try mac.configuration.load().graphs.first?.isPaused == true)
    }

    /// `..` after a symbolic link leads where the file system says, which is another graph
    /// here than the one beside the link.
    @Test func parentOfASymbolicLink() async throws {
        let (mac, _) = try await configured()
        _ = try await mac.create("b/g")
        #expect(try await mac.run(["add", "b/g"] + mac.remote).status == 0)
        try FileManager.default.createDirectory(
            atPath: mac.path("b/x"), withIntermediateDirectories: false)
        try FileManager.default.createSymbolicLink(
            atPath: mac.path("link"), withDestinationPath: mac.path("b/x"))
        #expect(try await mac.run(["pause", "link/../g"]).status == 0)
        let configuration = try mac.configuration.load()
        #expect(configuration.graph(directory: mac.path("b/g"))?.isPaused == true)
        #expect(configuration.graph(directory: mac.path("g"))?.isPaused == false)
    }

    /// Of several entries for a directory, the first one counts, also if another one has the
    /// path that the command gives.
    @Test func firstOfSeveralEntries() async throws {
        let (mac, _) = try await configured()
        let link = mac.root.appending(path: "link").path
        try FileManager.default.createSymbolicLink(
            atPath: link, withDestinationPath: mac.path("g"))
        let mark = RecoveryMark(.rebuild)
        try mac.configuration.change {
            var first = $0.graphs[0]
            (first.directory, first.pausedSince, first.recoveries) = (link, .now, [mark])
            $0.graphs.insert(first, at: 0)
        }
        #expect(try await mac.run(["add", "g"]).status == 0)
        let entries = try mac.configuration.load().graphs
        #expect(entries.map(\.directory) == [mac.path("g")])
        #expect(entries[0].isPaused && entries[0].recoveries == [mark])
    }

    /// A program that was killed left a file with a secret.
    @Test func leftoversGo() throws {
        let url = temporaryDirectory().appending(path: "credentials.json")
        let store = FileCredentialStore(url: url)
        let left = url.deletingLastPathComponent().appending(path: ".credentials.json.new")
        try Data("secret".utf8).write(to: left)
        let bucket = BucketID(endpoint: "https://e", bucket: "b")
        #expect(try store.load(for: bucket) == nil)
        #expect(!FileManager.default.fileExists(atPath: left.path))
        try Data("secret".utf8).write(to: left)
        try store.save(S3Credentials(accessKeyID: "a", secretAccessKey: "s"), for: bucket)
        #expect(!FileManager.default.fileExists(atPath: left.path))
        #expect(try store.load(for: bucket)?.accessKeyID == "a")
    }

    // MARK: Status and notices

    @Test func statusOfSeveral() async throws {
        let mac = Mac()
        #expect(try await mac.run(["status"]).text == """
            Sync service: not installed (the Nodal app installs it)
            Configuration: \(mac.configuration.url.path)
            No graphs are configured. ge sync add <dir> syncs one

            """)
        _ = try await mac.create("local")
        let local = try await mac.run(["status", "local"])
        #expect(local.status == 0)
        #expect(local.text.contains("  local, not synced (`ge sync add \(mac.path("local"))` syncs it)\n"))
        _ = try await mac.create("g")
        _ = try await mac.create("old")
        for name in ["g", "old"] { _ = try await mac.run(["add", name] + mac.remote) }
        _ = try await mac.run(["pause", "old"])
        // Only the test removes a graph, and only its own.
        try FileManager.default.moveItem(
            atPath: mac.path("old"), toPath: mac.path("moved"))
        let (status, text) = try await mac.run(["status"])
        #expect(status == 0)
        #expect(text.contains("  problem: syncing this graph is paused since "))
        #expect(text.contains("the directory is gone, so there is nothing to sync"))
        #expect(text.contains("  not sent: 1 change\n"))
        let one = try await mac.run(["status", "g"])
        #expect(one.text.contains(mac.path("g")), "\(one.text)")
        #expect(!one.text.contains(mac.path("old")), "\(one.text)")
        #expect(text.contains(
            "  engine: not running. Turn on “Sync service” in the sync settings of Nodal, or off and on "
                + "again if it is on\n"))
        _ = try FileManager.default.moveItem(atPath: mac.path("g"), toPath: mac.path("moved-g"))
        let broken = try await mac.run(["status"])
        #expect(broken.status == 1)
        #expect(broken.text.contains("  error: There is no graph at "))
    }

    /// The database can't have the reason, so the reader finds it: `ge sync status`, and the app by
    /// the same state.
    private func expectReason(
        _ reason: String, _ mac: Mac, isError: Bool = false,
        sourceLocation: SourceLocation = #_sourceLocation
    ) async throws {
        let (status, text) = try await mac.run(["status", "g"])
        #expect(text.contains(reason), "\(text)", sourceLocation: sourceLocation)
        #expect(!text.contains("Turn on"), "\(text)", sourceLocation: sourceLocation)
        #expect(status == (isError ? 1 : 0), sourceLocation: sourceLocation)
        if isError { return }
        let state = try await GraphSyncState(of: mac.store("g"), mac.configuration.load(), mac.context)
        let problems = state.problems(
            of: URL(filePath: mac.path("g"), directoryHint: .isDirectory), advice: .app)
        #expect(problems.count == 1 && problems[0].kind == .repair, "\(problems)",
            sourceLocation: sourceLocation)
        #expect(!problems[0].text.contains("ge sync"), sourceLocation: sourceLocation)
    }

    @Test(arguments: ["damaged", "newer", "empty"]) func saysWhyAGraphCantBeOpened(what: String) async throws {
        let mac = Mac()
        let database = URL(filePath: mac.path("g/graph.sqlite3"))
        do {
            let store = try await mac.create("g")
            _ = try await mac.run(["add", "g"] + mac.remote)
            if what == "newer" { try await store.setVersion(1_000) }
        }
        let reason = switch what {
        case "damaged": "graph.sqlite3 is not a database; keep it"
        case "newer": "(newer-database)"
        default: "graph.sqlite3 is missing or empty"
        }
        if what != "newer" {
            for name in ["-wal", "-shm"] { try? FileManager.default.removeItem(atPath: database.path + name) }
            try Data(what == "empty" ? [] : Array(repeating: 7, count: 8_192)).write(to: database)
        }
        try await mac.whileServing {
            try await eventually { mac.log.contains("Can't sync \(mac.path("g"))") && mac.log.contains(reason) }
        }
        try await expectReason(reason, mac, isError: true)
    }

    /// The engine runs then, but can't record why it gets nowhere.
    @Test func saysThatTheDatabaseCantBeWritten() async throws {
        let mac = Mac()
        _ = try await mac.create("g")
        _ = try await mac.run(["add", "g"] + mac.remote)
        let database = mac.path("g/graph.sqlite3")
        chmod(database, 0o400)
        defer { chmod(database, 0o600) }
        let reason = "an't use \(database): there is no permission for it (errno 13)"
        try await expectReason("  engine: not running. C\(reason)\n", mac)
        let lock = try await EngineLock.acquire(graph: URL(filePath: mac.path("g")))
        try await expectReason("  problem: syncing the graph failed: c\(reason) (sync-error)\n", mac)
        withExtendedLifetime(lock) {}
    }

    @Test func saysWhatTheServiceLacks() async throws {
        let mac = Mac()
        _ = try await mac.create("g")
        _ = try await mac.run(["add", "g"] + mac.remote)
        let cache = mac.root.appending(path: "support/cache").path
        try FileManager.default.createDirectory(atPath: cache, withIntermediateDirectories: true)
        chmod(cache, 0o500)
        defer { chmod(cache, 0o700) }
        try await mac.whileServing {
            try await eventually { mac.log.contains("Can't sync \(mac.path("g"))") }
        }
        try await expectReason("  engine: not running. Can't use \(cache): ", mac)
    }

    @Test func saysThatTheServiceHasNoCredentials() async throws {
        let bucket = InMemoryObjectStore()
        let mac = Mac {
            $0.bucket = { _, stored in
                _ = try stored()
                return bucket
            }
        }
        _ = try await mac.create("g")
        _ = try await mac.run(
            ["add", "g", "--endpoint", "https://e.example", "--bucket", "b", "--prefix", "p"])
        try await mac.whileServing {
            try await eventually { mac.log.contains("Can't sync \(mac.path("g"))") }
        }
        try await expectReason(
            "  engine: not running. No credentials for bucket b are stored on this Mac.", mac)
    }

    /// The service may be off all the same, so both are said.
    @Test func warnsOfAProtectedFolder() async throws {
        let home = temporaryDirectory()
        let mac = Mac { $0.places = GraphPlaces(home: home) }
        let graph = home.appending(path: "Documents/g", directoryHint: .isDirectory).path
        try FileManager.default.createDirectory(
            at: home.appending(path: "Documents"), withIntermediateDirectories: true)
        _ = try await mac.create("g")
        try FileManager.default.moveItem(atPath: mac.path("g"), toPath: graph)
        _ = try await mac.run(["add", graph] + mac.remote)
        let text = try await mac.run(["status", graph]).text
        #expect(text.contains(/engine: not running\. Turn on .*is on\. .*\(protected-folder\)\n/), "\(text)")
    }

    /// By their reasons: an update, or what the error says.
    @Test func changesThatWait() async throws {
        let mac = Mac()
        let store = try await mac.create("g")
        for _ in 0..<4 { try await store.write { _ = try $0.createNode() } }
        _ = try await mac.run(["add", "g"] + mac.remote)
        for (change, state) in [(1, 1), (2, 1), (3, 2), (4, 4)] {
            try await store.setState(of: change, state)
        }
        let text = try await mac.run(["status", "g"]).text
        #expect(text.contains("  2 changes aren't applied yet\n"))
        #expect(text.contains("  1 change waits for an update\n"))
        #expect(text.contains("  invalid: 1 change\n"))
        try await store.setState(of: 2, 3)
        try await store.setLastErrors(["no space (x)"])
        #expect(try await mac.run(["status", "g"]).text
            .contains("  1 change isn't applied yet, and the problem above says why\n"))
    }

    /// As the engine records it. The code at the end says that it can end by itself.
    @Test func filesThatDoNotCome() async throws {
        let mac = Mac()
        let store = try await mac.create("g")
        _ = try await mac.run(["add", "g"] + mac.remote)
        let error = "Couldn't download a file that this device keeps: Could not reach object storage "
            + "for GET p/blobs/1: The network connection was lost. (NSURLErrorDomain -1005)"
        try await store.setLastErrors([error], kinds: ["downloads"])
        #expect(try await mac.run(["status", "g"]).text
            .contains("  problem: syncing the graph failed: \(error) (sync-error)\n"))
    }

    @Test func dismisses() async throws {
        let mac = Mac()
        let store = try await mac.create("g")
        #expect(try await mac.run(["dismiss", "g"]).text == "\(mac.path("g")) has no notices\n")
        _ = try await mac.run(["add", "g"] + mac.remote)
        try await store.addNotice(.fileMissing, "a file is missing (file-missing)")
        #expect(try await mac.run(["status"]).text
            .contains("problem: file missing: a file is missing (file-missing). `ge sync dismiss "))
        #expect(try await mac.run(["dismiss", "g"]).text
            == "Dismissed 1 notice of \(mac.path("g"))\n")
        #expect(try await store.notices().isEmpty)
    }

    @Test func allFiles() async throws {
        let mac = Mac()
        let store = try await mac.create("g")
        let contents = try (1...3).map { try store.content(Data(repeating: $0, count: 1_500_000)) }
        try await store.write {
            let node = try $0.createNode()
            for content in contents { try $0.setData(content, of: node) }
        }
        let refused = try await mac.run(["all-files", "g", "on"])
        #expect(refused.status == 1)
        #expect(refused.text.contains("(not-synced)"))
        #expect(try await !store.keepsAllFiles())

        _ = try await mac.run(["add", "g"] + mac.remote)
        let kept = "The sync service keeps every file of the graph on this device from now on, "
            + "replaced versions included\n"
        #expect(try await mac.run(["all-files", "g", "on"]).text
            == "This device has every file of \(mac.path("g"))\n" + kept)
        #expect(try await store.keepsAllFiles())
        #expect(try await mac.run(["all-files", "g", "off"]).text.contains("only when a program"))
        #expect(try await !store.keepsAllFiles())

        for content in contents {
            try FileManager.default.removeItem(at: store.blobs.url(for: content.hash!))
        }
        #expect(try await mac.run(["all-files", "g", "on"]).text
            == "To be downloaded: 3 files (4.5 MB), of which 2 files (3 MB) only for replaced "
                + "versions\n" + kept)
    }

    /// Its files may be on no other device, so the user mustn't think that all are here.
    @Test func allFilesButThoseOfAnUnknownChange() async throws {
        let mac = Mac()
        let store = try await mac.create("g")
        _ = try await mac.run(["add", "g"] + mac.remote)
        try await store.setState(of: 1, 2)
        let text = try await mac.run(["all-files", "g", "on"]).text
        #expect(text.contains("\n1 change waits for an update of this program"), "\(text)")
        #expect(text.contains("(upgrade-needed)"), "\(text)")
    }

    @Test func statusDuringALongWrite() async throws {
        let mac = Mac()
        let store = try await mac.create("g")
        let line = "  a large change is being written\n"
        #expect(try await !mac.run(["status", "g"]).text.contains(line))
        await store.announceLongWrite()
        #expect(try await mac.run(["status", "g"]).text.contains(line))
    }

    // MARK: Retiring and rejoining

    /// Two Macs that sync a graph `g`, while their services run.
    private func pair(
        _ body: (Mac, LogStore, Mac, LogStore) async throws -> Void
    ) async throws {
        let mac = Mac(), other = Mac(bucketOf: mac)
        let one = try await mac.create("g")
        let id = try await one.graphID().hex
        _ = try await mac.run(["add", "g"] + mac.remote)
        try await mac.whileServing {
            try await eventually { try await one.unsentChanges().count == 0 }
            try await other.whileServing {
                let join = try await other.run(["join", "g", id] + mac.remote)
                try #require(join.status == 0, "\(join.text)")
                let two = try other.store("g")
                let device = try await two.deviceID()
                try await eventually { try await one.devices().contains { $0.device == device } }
                try await eventually { try await two.syncState().repair == nil }
                try await body(mac, one, other, two)
            }
        }
    }

    @Test func retiresAnotherDevice() async throws {
        try await pair { mac, one, other, two in
            let old = try await two.deviceID(), own = try await one.deviceID()
            let name = try #require(try await one.devices().first { $0.device == old }?.name)
            // Both are on this computer, and so have its name.
            let several = try await mac.run(["retire", "g", name, "--yes"])
            #expect(several.status == 1)
            #expect(several.text.contains("(several-devices)"))
            for device in [old, own] { #expect(several.text.contains("\n  \(device.hex) ")) }
            for text in [String(own.hex.prefix(6)), own.hex] {
                let refused = try await mac.run(["retire", "g", text, "--yes"])
                #expect(refused.status == 1)
                #expect(refused.text.contains("ge sync retire without a device (own-device)"))
            }
            for text in [String(old.hex.prefix(5)), "nobody", "", GraphID.random().hex] {
                let refused = try await mac.run(["retire", "g", text, "--yes"])
                #expect(refused.status == 1)
                #expect(refused.text.contains("(device-not-found)"))
            }

            // The engine says why it couldn't.
            try await one.record(DeviceRecord(
                device: .random(), name: "Phone", program: "", count: 0, lastIDs: [], seen: 0))
            let failed = try await mac.run(["retire", "g", "Phone", "--yes"])
            #expect(failed.status == 1)
            #expect(failed.text.contains("(device-has-no-status)"), "\(failed.text)")

            let words = ["retire", "g", String(old.hex.prefix(6)).uppercased()]
            let unasked = try await mac.run(words)
            #expect(unasked.status == 1)
            #expect(unasked.text.contains("(needs-confirmation)"))
            let declined = try await mac.run(words, answers: ["n"])
            #expect(declined.status == 1)
            for part in [
                "when it next connects", "rejoin as a new device", "revoke the bucket's credential",
                "replace the graph's key",
            ] {
                #expect(unasked.text.contains(part))
                #expect(declined.text.contains(part))
            }
            let progress = try #require(try await one.retirement(of: old))
            #expect(!progress.isRequested && !progress.isRetired && progress.error == nil)

            let retired = try await mac.run(words, answers: ["y"])
            #expect(retired.status == 0, "\(retired.text)")
            #expect(retired.text.contains("is retired. It stops syncing when it next connects"))
            #expect(try await one.retirement(of: old)?.isRetired == true)
            try await eventually { try await two.syncState().isRetired }
            for words in [["retire", "g"], ["retire", "g", own.hex, "--yes"]] {
                let refused = try await other.run(words)
                #expect(refused.status == 1)
                #expect(refused.text.contains("(device-retired)"))
            }

            let node = try await two.write { try $0.createNode() }
            // The way that the status names while it is paused too works.
            #expect(try await other.run(["pause", "g"]).status == 0)
            let paused = try await other.run(["status", "g"])
            let path = shellQuoted(other.path("g"))
            #expect(paused.text.contains(
                "after `ge sync resume \(path)`, `ge sync rejoin \(path)` makes it a new device (device-retired)"),
                "\(paused.text)")
            let tooEarly = try await other.run(["rejoin", "g"])
            #expect(tooEarly.status == 1)
            #expect(tooEarly.text.contains("(graph-paused)"), "\(tooEarly.text)")
            #expect(try await other.run(["resume", "g"]).status == 0)
            let rejoined = try await other.run(["rejoin", "g"])
            #expect(rejoined.status == 0, "\(rejoined.text)")
            let new = try await two.deviceID()
            #expect(new != old)
            #expect(rejoined.text.contains("syncs as a new one now, with the id \(new.hex)"))
            #expect(!rejoined.text.contains("(device-retired)"))
            #expect(!rejoined.text.contains("isn't retired"))
            try await eventually { try await one.nodes().contains(node) }
        }
    }

    /// The user is to see that nothing came from it for long, and nothing more happens to it.
    @Test func silentDevices() {
        func line(days: Double) -> String {
            let seen = Date(timeIntervalSinceNow: -days * 86_400).timeIntervalSince1970
            let record = DeviceRecord(
                device: .random(), name: "Phone", program: "", count: 0, lastIDs: [],
                seen: Int64(seen * 1_000))
            return GraphStatus.line(
                of: .init(record: record, label: "Phone", isOwn: false, isBehind: false),
                SyncStatus())
        }
        #expect(!line(days: 29.9).contains("inactive"))
        for days in [30.1, 4_000] {
            #expect(line(days: days).hasSuffix(", inactive"))
            #expect(!line(days: days).contains("retired"))
        }
    }

    /// Nobody can tell whether the graph is paused then. The engine goes on syncing, and carries
    /// out what was asked once it can read the file again.
    @Test(arguments: [false, true]) func requestsWithoutTheConfiguration(
        isRejoin: Bool
    ) async throws {
        try await pair { mac, one, _, two in
            let own = try await one.deviceID(), other = try await two.deviceID()
            let file = mac.configuration.url, good = try Data(contentsOf: file)
            try Data("{".utf8).write(to: file)
            if isRejoin {
                try await one.requestRejoin(of: own)
            } else {
                try await one.requestRetirement(of: other)
            }
            // Its upload shows that the engine has had a look at the request.
            let node = try await one.write { try $0.createNode() }
            try await eventually { try await two.nodes().contains(node) }
            #expect(try await one.deviceID() == own)
            #expect(try await !two.syncState().isRetired)
            #expect(isRejoin
                ? try await one.syncState().isRejoinRequested
                : try await one.retirement(of: other)?.isRequested == true)
            try good.write(to: file)
            try await one.renewRequest(of: isRejoin ? nil : other)
            try await eventually {
                isRejoin
                    ? try await one.deviceID() != own : try await two.syncState().isRetired
            }
        }
    }

    /// The configuration names the bucket that the graph has moved to, or one by mistake. Each of the
    /// ways that the warning names makes this a new device, which sends what was changed here.
    @Test(arguments: [true, false]) func waysOutOfARetiredDeviceElsewhere(hasMoved: Bool) async throws {
        try await pair { mac, one, other, two in
            #expect(try await other.run(["retire", "g"]).status == 0)
            let new = Array(mac.remote.dropLast()) + ["new"]
            if hasMoved {
                let move = try await mac.run(["repair", "g", "--yes"] + new)
                #expect(move.status == 0, "\(move.text)")
            }
            let node = try await two.write { try $0.createNode() }
            #expect(try await other.run(["add", "g"] + new).status == 0)
            try await eventually {
                try await two.syncState().lastError?.contains("(remote-changed)") == true
            }
            let refused = try await other.run(["rejoin", "g"])
            #expect(refused.status == 1 && refused.text.hasSuffix("(remote-changed)\n"), "\(refused.text)")
            let commands = refused.text.matches(of: /`ge sync ([^`]*)`/).map {
                $0.1.replacing("'", with: "").split(separator: " ").map(String.init)
            }
            try #require(commands.map(\.first) == ["join", "add", "rejoin"], "\(refused.text)")
            for command in hasMoved ? [commands[0] + ["--yes"]] : Array(commands[1...]) {
                let done = try await other.run(command)
                #expect(done.status == 0, "\(done.text)")
            }
            #expect(try await !two.syncState().isRetired)
            try await eventually { try await one.nodes().contains(node) }
        }
    }

    @Test func retiresThisDevice() async throws {
        try await pair { mac, one, other, two in
            let old = try await two.deviceID()
            let node = try await two.write { try $0.createNode() }
            let retired = try await other.run(["retire", "g"])
            #expect(retired.status == 0, "\(retired.text)")
            #expect(retired.text.contains(
                "This device is retired, and no longer syncs. Everything was sent to \(mac.place)."))
            #expect(try await two.syncState().isRetired)
            try await eventually {
                let hasNode = try await one.nodes().contains(node)
                let progress = try await one.retirement(of: old)
                return hasNode && progress?.isRetired == true
            }
            #expect(try await other.run(["rejoin", "g"]).status == 0)

            // One that isn't retired can do it too.
            let live = try await one.deviceID()
            let again = try await mac.run(["rejoin", "g"])
            #expect(again.status == 0, "\(again.text)")
            #expect(try await one.deviceID() != live)
            #expect(again.text.contains(
                "Its old id \(live.hex.prefix(6)) isn't retired. `ge sync retire "))
        }
    }

    /// Nothing is asked of a graph that isn't synced, or is paused.
    @Test func requestsThatAreRefused() async throws {
        let mac = Mac()
        let store = try await mac.create("g")
        let all = [["retire", "g"], ["retire", "g", "--force"], ["rejoin", "g"]]
        for words in all + [["retire", "g", "123456", "--yes"]] {
            let (status, text) = try await mac.run(words)
            #expect(status == 1)
            #expect(text.contains("(not-synced)"), "\(text)")
        }
        _ = try await mac.run(["add", "g"] + mac.remote)
        // It has no row yet.
        let own = try await store.deviceID()
        #expect(try await mac.run(["retire", "g", own.hex]).text.contains("(own-device)"))

        // Without a service, the request ends with the command.
        for (words, code) in zip(all, ["(changes-not-sent)", "", ""]) {
            let (status, text) = try await mac.run(words)
            #expect(status == 1)
            #expect(text.contains("(sync-service-not-running)"), "\(text)")
            #expect(code.isEmpty || text.contains(code), "\(text)")
        }
        #expect(try await store.retirement(of: own)?.isRequested != true)
        #expect(try await !store.syncState().isRejoinRequested)

        let other = DeviceID.random()
        try await store.record(DeviceRecord(
            device: other, name: "Phone", program: "", count: 0, lastIDs: [], seen: 0))
        #expect(try await mac.run(["pause", "g"]).status == 0)
        for words in all + [["retire", "g", "Phone", "--yes"]] {
            let (status, text) = try await mac.run(words)
            #expect(status == 1)
            #expect(text.contains("ge sync resume"), "\(text)")
            #expect(text.contains("(graph-paused)"))
        }
    }

    /// A graph that has sent everything, without a service.
    /// - Parameter patience: is asked for again for each command.
    private func synced(
        patience: @autoclosure @escaping @Sendable () -> Duration
    ) async throws -> (Mac, LogStore) {
        let mac = Mac { $0.patience = patience() }
        let store = try await mac.create("g")
        _ = try await mac.run(["add", "g"] + mac.remote)
        try await mac.whileServing {
            try await eventually {
                let isSent = try await store.unsentChanges().count == 0
                let state = try await store.syncState()
                return isSent && state.repair == nil
            }
        }
        return (mac, store)
    }

    /// The test holds the graph's lock like an engine that does nothing.
    private func withBusyEngine(
        patience: Duration = .seconds(3_600), _ body: (Mac, LogStore, EngineLock) async throws -> Void
    ) async throws {
        let (mac, store) = try await synced(patience: patience)
        let lock = try #require(try await EngineLock.tryAcquire(graph: store.directory))
        try await body(mac, store, lock)
    }

    // MARK: Looking

    @Test func looksNow() async throws {
        let (mac, store) = try await synced(patience: .seconds(3_600))
        let refused = try await mac.run(["now", "g"])
        #expect(refused.status == 1 && refused.text.contains("(sync-service-not-running)"))
        #expect(try await store.syncState().lookRequested == nil)
        try await mac.whileServing {
            try await eventually { try EngineLock.isHeld(graph: store.directory) }
            let before = try await store.syncState().now
            let (status, text) = try await mac.run(["now", "g"])
            #expect(status == 0 && text == "Looked into the bucket of \(mac.path("g"))\n", "\(text)")
            #expect(try await store.syncState().lastLook ?? 0 >= before)
            let large = try await mac.run(["now", "g", "--large-files"])
            #expect(large.status == 0 && large.text.contains(" go up over any connection, as soon as the bucket "
                + "can be reached, unless it refuses them. "), "\(large.text)")
            // Nothing is left that it is for.
            try await eventually { try await store.sendingAnywhere() == nil }
            // The bucket can't be read any more. In one step, since the service makes a bucket's
            // directory again when it is gone.
            let aside = mac.root.appending(path: "aside").path
            try Data().write(to: URL(filePath: aside))
            try #require(renamex_np(aside, mac.bucketURL.path, UInt32(RENAME_SWAP)) == 0)
            let failed = try await mac.run(["now", "g"])
            #expect(failed.status == 1, "\(failed.text)")
            #expect(failed.text.contains("Couldn't look into the bucket of \(mac.path("g")): "), "\(failed.text)")
            #expect(try await store.syncState().lookRequested == nil)
            // The permission is there all the same, and that is said.
            try await store.write { _ = try $0.createNode() }
            let allowed = try await mac.run(["now", "g", "--large-files"])
            #expect(allowed.status == 1 && allowed.text.contains(" go up over any connection, "), "\(allowed.text)")
            #expect(try await store.sendingAnywhere() != nil)
        }
    }

    /// Each command says once why a large file isn't sent. A move says that the file comes along.
    @Test func saysOnceThatAFilmWaits() async throws {
        let buckets = ["p": InMemoryObjectStore(), "q": InMemoryObjectStore(), "r": InMemoryObjectStore()]
        let isImpatient = Atomic(false), isMetered = Atomic(true)
        let mac = Mac {
            $0.conditions = {
                AsyncStream { $0.yield(.init(isMetered: isMetered.load(ordering: .relaxed))) }
            }
            $0.bucket = { remote, _ in buckets[remote.prefix]! }
            if isImpatient.load(ordering: .relaxed) { $0.patience = .milliseconds(10) }
        }
        let endpoint = "https://e.example"
        mac.credentials.save(
            S3Credentials(accessKeyID: "AK", secretAccessKey: "s1"),
            for: BucketID(endpoint: endpoint, bucket: "b"))
        func place(_ prefix: String) -> [String] {
            ["--endpoint", endpoint, "--bucket", "b", "--prefix", prefix]
        }
        let store = try await mac.create("g")
        let added = try await mac.run(["add", "g"] + place("p"))
        #expect(added.status == 0, "\(added.text)")
        #expect(try await !store.hasLargeFile())
        let film = try store.content(Data(repeating: 7, count: 20_000_001))
        try await store.write { try $0.setData(film, of: try $0.createNode()) }
        #expect(try await store.hasLargeFile())
        let wait = "All files above 20 MB are sent to the new place, also those that were sent before, "
            + "and wait for Wi-Fi there.\n\(mac.path("g")) syncs with "
        try await mac.whileServing {
            try await eventually { try await store.activity().held != nil }
            let now = try await mac.run(["now", "g"])
            #expect(now.text.contains("1 change waits for Wi-Fi because of 1 large file (20 MB). "), "\(now.text)")
            #expect(now.text.contains("--large-files` sends it now, over any connection"), "\(now.text)")
            // These two end only when they give up.
            isImpatient.store(true, ordering: .relaxed)
            for (words, code) in [
                (["retire", "g"], "(changes-not-sent)"), (["repair", "g"], "(stopped-waiting)"),
            ] {
                let (status, text) = try await mac.run(words)
                #expect(status == 1 && text.contains(code), "\(text)")
                #expect(text.components(separatedBy: "(waiting-for-wifi)").count == 2, "\(text)")
                #expect(text.contains("the warning above says what is in the way"), "\(text)")
            }
            // The user lets it go once the graph is at its new place.
            isImpatient.store(false, ordering: .relaxed)
            let (status, text) = try await mac.run(["repair", "g", "--yes"] + place("q")) { line in
                if line.hasPrefix("Moved ") { Task { try? await store.sendAnywhere() } }
            }
            #expect(status == 0, "\(text)")
            #expect(try await store.unsentChanges().count == 0)
            #expect(text.contains("1 large file (20 MB) isn't in the old bucket and goes to the new one"), "\(text)")
            #expect(!text.contains("(old-bucket-unread)"), "\(text)")
            #expect(text.contains("Moved \(mac.path("g")) to "), "\(text)")
            #expect(text.contains(wait), "\(text)")

            // Another command sees the new connection, and the engine the one that it began with.
            isMetered.store(false, ordering: .relaxed)
            let onWiFi = try await mac.run(["repair", "g", "--yes"] + place("r")) { line in
                if line.hasPrefix("Moved ") { Task { try? await store.sendAnywhere() } }
            }
            #expect(onWiFi.status == 0 && !onWiFi.text.contains("20 MB"), "\(onWiFi.text)")
        }
    }

    /// The drive of a `file:` bucket isn't connected. What the user asks for then waits.
    @Test func commandsWithoutTheBucketsFolder() async throws {
        let isImpatient = Atomic(false)
        let (mac, store) = try await synced(
            patience: isImpatient.load(ordering: .relaxed) ? .milliseconds(10) : .seconds(3_600))
        let files = FileManager.default, aside = mac.root.appending(path: "aside")
        let graph = try await store.graphID().hex
        try files.moveItem(at: mac.bucketURL, to: aside)
        try await mac.whileServing {
            try await store.write { _ = try $0.createNode() }
            func expect(_ words: [String], _ status: Int32, _ part: String) async throws {
                let result = try await mac.run(words)
                #expect(result.status == status && result.text.contains(part), "\(words): \(result.text)")
                #expect(!files.fileExists(atPath: mac.bucketURL.path), "\(words)")
                #expect(!files.fileExists(atPath: mac.path("new")), "\(words)")
            }
            let missing = "(bucket-folder-missing)"
            try await eventually {
                try await mac.run(["status", "g"]).text.contains("Bucket offline. 1 unsynced change")
            }
            try await expect(["now", "g"], 1, missing)
            try await expect(["join", "new", graph] + mac.remote, 1, missing)
            try await expect(["join", "new"] + mac.remote, 1, missing)
            try await expect(["add", "g"] + mac.remote, 0, "Syncing ")
            // These two end only when they give up.
            isImpatient.store(true, ordering: .relaxed)
            try await expect(["repair", "g"], 1, "(stopped-waiting)")
            try await expect(["retire", "g"], 1, "(changes-not-sent)")
            isImpatient.store(false, ordering: .relaxed)
            #expect(try await store.notices() == [])
            #expect(try await store.unsentChanges().count == 1)

            try files.moveItem(at: aside, to: mac.bucketURL)
            try await eventually { try EngineLock.isHeld(graph: store.directory) }
            _ = try await mac.run(["now", "g"])
            try await eventually {
                let isSent = try await store.unsentChanges().count == 0
                let state = try await store.syncState()
                return isSent && state.repair == nil && state.lastErrors == []
            }
            #expect(try await store.notices() == [])
        }
    }

    /// Only these make the folder of a `file:` bucket.
    @Test func addAndMoveMakeTheBucketsFolder() async throws {
        let mac = Mac(), files = FileManager.default
        let store = try await mac.create("g")
        func place(_ name: String) -> (arguments: [String], lock: String) {
            let endpoint = mac.root.appending(path: name, directoryHint: .isDirectory)
            return (
                ["--endpoint", endpoint.absoluteString, "--bucket", "b", "--prefix", "p"],
                endpoint.appending(path: "b/.lock").path
            )
        }
        let closed = mac.root.appending(path: "closed")
        try files.createDirectory(at: closed, withIntermediateDirectories: false)
        #expect(chmod(closed.path, 0o555) == 0)
        let refused = try await mac.run(["add", "g"] + place("closed/c").arguments)
        #expect(refused.status == 1 && refused.text.contains("(errno 13)"), "\(refused.text)")
        #expect(try await store.syncState().mode == .local)

        let first = place("one/a"), second = place("two/a")
        #expect(try await mac.run(["add", "g"] + first.arguments).status == 0)
        #expect(files.fileExists(atPath: first.lock))
        try await mac.whileServing {
            try await eventually { try await !store.syncState().isFirstSyncPending }
            let moved = try await mac.run(["repair", "g", "--yes"] + second.arguments)
            #expect(moved.status == 0, "\(moved.text)")
        }
        #expect(files.fileExists(atPath: second.lock))
    }

    /// The folder is a copy without hidden files, or there is none any more. The error says what
    /// helps.
    @Test(arguments: [false, true])
    func bucketsFolderThatNeverComesBack(isCopy: Bool) async throws {
        let (mac, store) = try await synced(patience: .seconds(3_600))
        let files = FileManager.default, bucket = mac.bucketURL.appending(path: "b")
        let lock = bucket.appending(path: ".lock")
        try files.removeItem(at: isCopy ? lock : bucket)
        try await mac.whileServing {
            try await store.write { _ = try $0.createNode() }
            try await eventually { try EngineLock.isHeld(graph: store.directory) }
            let now = try await mac.run(["now", "g"])
            #expect(now.status == 1)
            #expect(now.text.contains("If you moved the folder, move it back. Only if its drive"))
            #expect(now.text.contains("make the empty file \(lock.path), with its folder, and then run "
                + "ge sync repair (bucket-folder-missing)"), "\(now.text)")
            try files.createDirectory(at: bucket, withIntermediateDirectories: true)
            try Data().write(to: lock)
            let repaired = try await mac.run(["repair", "g"])
            #expect(repaired.status == 0, "\(repaired.text)")
            #expect(try await store.unsentChanges().count == 0)
            let other = Mac(bucketOf: mac)
            try await other.whileServing {
                let graph = try await store.graphID().hex
                let joined = try await other.run(["join", "g", graph] + mac.remote)
                #expect(joined.status == 0, "\(joined.text)")
                #expect(try await other.store("g").nodes() == store.nodes())
            }
        }
    }

    /// Made for another graph, it would take the edits of the first.
    @Test func anotherGraphMakesNoStandIn() async throws {
        let (mac, store) = try await synced(patience: .seconds(3_600))
        let files = FileManager.default, aside = mac.root.appending(path: "aside")
        let added = try await mac.create("added"), moved = try await mac.create("moved")
        let elsewhere = mac.root.appending(path: "elsewhere").absoluteString
        #expect(try await mac.run(
            ["add", "moved", "--endpoint", elsewhere, "--bucket", "b", "--prefix", "p"]).status == 0)
        try files.moveItem(at: mac.bucketURL, to: aside)
        try await store.write { _ = try $0.createNode() }
        // The same directory in other words.
        let place = ["--endpoint", String(mac.bucketURL.absoluteString.dropLast())]
            + mac.remote.dropFirst(2)
        try await mac.whileServing {
            let add = try await mac.run(["add", "added"] + place)
            #expect(add.status == 0 && add.text.contains("(bucket-folder-missing)"), "\(add.text)")
            for bucket in ["b", "b/"] {
                let move = try await mac.run(
                    ["repair", "moved", "--yes"] + place.map { $0 == "b" ? bucket : $0 })
                #expect(move.status == 1 && move.text.contains("(bucket-folder-missing)"),
                    "\(move.text)")
            }
            // The graph's own bucket, also with another prefix.
            let own = try await mac.run(["repair", "g", "--yes"] + mac.remote.dropLast() + ["q"])
            #expect(own.status == 1 && own.text.contains("(bucket-folder-missing)"), "\(own.text)")
            try await eventually { try EngineLock.isHeld(graph: store.directory) }
            _ = try await mac.run(["now", "g"])
            #expect(!files.fileExists(atPath: mac.bucketURL.path))
            #expect(try await store.unsentChanges().count == 1)

            try files.moveItem(at: aside, to: mac.bucketURL)
            for (name, graph) in [("g", store), ("added", added)] {
                try await eventually { try EngineLock.isHeld(graph: graph.directory) }
                _ = try await mac.run(["now", name])
                try await eventually { try await graph.unsentChanges().count == 0 }
            }
            #expect(try await moved.syncState().remote?.endpoint == elsewhere)
        }
    }

    /// The configuration was changed by `add`. What that says leads to a bucket that is new, while
    /// a repair alone can't know whether the bucket's drive is away.
    @Test func repairMakesNoFolderForAChangedEntry() async throws {
        let (mac, store) = try await synced(patience: .seconds(3_600))
        let new = mac.root.appending(path: "new", directoryHint: .isDirectory)
        let place = ["--endpoint", new.absoluteString, "--bucket", "b", "--prefix", "p"]
        let add = try await mac.run(["add", "g"] + place)
        let word = shellQuoted(mac.path("g"))
        for command in [
            "`ge sync add \(word) \(mac.remote.joined(separator: " "))`\n",
            "`ge sync repair \(word) \(place.joined(separator: " "))`\n",
        ] { #expect(add.text.contains(command), "\(add.text)") }
        try await mac.whileServing {
            let refused = try await mac.run(["repair", "g", "--yes"])
            #expect(refused.status == 1 && refused.text.contains("(bucket-folder-missing)"),
                "\(refused.text)")
            #expect(!FileManager.default.fileExists(atPath: new.path))
            #expect(try await store.syncState().remote == mac.place)

            #expect(try await mac.run(["add", "g"] + mac.remote).status == 0)
            let moved = try await mac.run(["repair", "g", "--yes"] + place)
            #expect(moved.status == 0, "\(moved.text)")
        }
        #expect(try await store.syncState().remote?.endpoint == new.absoluteString)
    }

    /// Two ask, and each gets the answer to its own request.
    @Test func waitsForTheAnswerToItsRequest() async throws {
        try await withBusyEngine { mac, store, _ in
            func ask() async throws -> (command: Task<(status: Int32, text: String), any Error>, request: Int64) {
                let last = try await store.syncState().lookRequested
                let command = Task { try await mac.run(["now", "g"]) }
                try await eventually { try await store.syncState().lookRequested != last }
                return (command, try #require(try await store.syncState().lookRequested))
            }
            let first = try await ask(), second = try await ask()
            try await store.recordLook(
                began: 1, answer: LookAnswer(request: first.request, problem: "lost (x)"))
            let failed = try await first.command.value
            #expect(failed.status == 1)
            #expect(failed.text.contains("Couldn't look into the bucket of \(mac.path("g")): lost (x)"))
            #expect(try await store.syncState().lookRequested == second.request)
            try await store.recordLook(began: 2, answer: LookAnswer(request: second.request))
            #expect(try await second.command.value.status == 0)
        }
    }

    /// An older engine doesn't know of requests. Whatever else goes on doesn't prolong the wait.
    @Test func stopsWaitingForALook() async throws {
        try await withBusyEngine(patience: .seconds(1)) { mac, store, _ in
            let edits = Task {
                while !Task.isCancelled {
                    try await store.write { _ = try $0.createNode() }
                    try await Task.sleep(for: .milliseconds(50))
                }
            }
            defer { edits.cancel() }
            let (status, text) = try await mac.run(["now", "g"])
            #expect(status == 1 && text.contains("Sync goes on by itself. "), "\(text)")
            #expect(text.contains("(look-not-ended)"))
        }
    }

    /// Another program has a long write, which can take minutes.
    private func holdDatabase(of store: LogStore) async throws -> (SQLiteConnection, Announcement?) {
        let holder = try SQLiteConnection(
            path: store.directory.appending(path: LogStore.databaseFileName).path, create: false)
        try await eventually { try holder.beginIfFree() }
        return (holder, Announcement(.longWrite, in: store.directory))
    }

    @Test func stopsWaitingToAskForALook() async throws {
        try await withBusyEngine(patience: .seconds(1)) { mac, store, _ in
            let held = try await holdDatabase(of: store)
            let (status, text) = try await mac.run(["now", "g"])
            #expect(status == 1 && text.contains("(sqlite-error 5: "), "\(text)")
            try held.0.execute("ROLLBACK")
            #expect(try await store.syncState().lookRequested == nil)
        }
    }

    @Test func asksTheOthersWhileOneIsHeldUp() async throws {
        let mac = Mac()
        for name in ["g", "h"] {
            _ = try await mac.create(name)
            #expect(try await mac.run(["add", name] + mac.remote.dropLast() + [name]).status == 0)
        }
        try await mac.whileServing {
            for name in ["g", "h"] {
                try await eventually { try await mac.store(name).syncState().lastLook != nil }
            }
            let held = try await holdDatabase(of: try mac.store("g"))
            let said = Mutex("")
            let command = Task {
                try await mac.run(["now"]) { text in said.withLock { $0 += text + "\n" } }
            }
            try await eventually {
                said.withLock { $0.contains("Looked into the bucket of \(mac.path("h"))\n") }
            }
            #expect(!said.withLock { $0.contains(mac.path("g")) })
            try held.0.execute("ROLLBACK")
            let (status, text) = try await command.value
            #expect(status == 0 && text.contains("Looked into the bucket of \(mac.path("g"))\n"), "\(text)")
        }
    }

    /// A recovery takes the engine's lock, and an entry with its mark has no engine.
    @Test func aRecoveryIsNoEngine() async throws {
        try await withBusyEngine { mac, store, _ in
            func state() async throws -> GraphSyncState {
                try await GraphSyncState(of: store, mac.configuration.load(), mac.context)
            }
            func line() async throws -> String {
                let state = try await state()
                return state.line(state.problems(of: store.directory, advice: .ge))
            }
            #expect(try await state().isRunning)
            #expect(try await line().hasPrefix("Up to date"))
            try mac.configuration.change { $0.graphs[0].recoveries = [RecoveryMark(.rebuild)] }
            #expect(try await line() == "Waiting for the end of a rebuild")
            try mac.configuration.change { ($0.graphs[0].recoveries, $0.graphs[0].pausedSince) = ([], .now) }
            #expect(try await line().hasPrefix("Paused since"))
            try mac.configuration.change { $0.graphs = [] }
            #expect(try await line() == "Syncing isn't set up on this device")
        }
    }

    /// A paused one is left alone, and doesn't keep the others from it.
    @Test func looksIntoEveryGraph() async throws {
        let mac = Mac()
        #expect(try await mac.run(["now"]).text.contains("No graphs are configured"))
        for name in ["g", "h", "p"] {
            _ = try await mac.create(name)
            #expect(try await mac.run(["add", name] + mac.remote.dropLast() + [name]).status == 0)
        }
        _ = try await mac.run(["pause", "p"])
        try await mac.whileServing {
            try await eventually {
                try ["g", "h"].allSatisfy { try EngineLock.isHeld(graph: try mac.store($0).directory) }
            }
            let (status, text) = try await mac.run(["now"])
            #expect(status == 1)
            for name in ["g", "h"] {
                #expect(text.contains("Looked into the bucket of \(mac.path(name))\n"), "\(text)")
            }
            #expect(text.contains("\(mac.path("p")): ") && text.contains("(graph-paused)"), "\(text)")
            #expect(try await mac.store("p").syncState().lookRequested == nil)
            #expect(try mac.configuration.load().graph(directory: mac.path("p"))?.graph.isPaused == true)
        }
    }

    /// The engine stops, and the next one looks anyway.
    @Test func aPauseEndsTheWaitForALook() async throws {
        let (mac, store) = try await synced(patience: .seconds(3_600))
        var lock = try await EngineLock.tryAcquire(graph: store.directory)
        #expect(lock != nil)
        let command = Task { try await mac.run(["now", "g"]) }
        try await eventually { try await store.syncState().lookRequested != nil }
        let pause = Task { try await mac.run(["pause", "g"]) }
        try await eventually {
            try mac.configuration.load().graph(directory: mac.path("g"))?.graph.isPaused == true
        }
        lock = nil
        let (status, text) = try await command.value
        #expect(status == 1 && text.contains("(graph-paused)"), "\(text)")
        #expect(try await pause.value.status == 0)
    }

    /// The change is written before the engine can send it.
    @Test func retiresWithAChange() async throws {
        let (mac, store) = try await synced(patience: .seconds(3_600))
        var lock = try await EngineLock.tryAcquire(graph: store.directory)
        #expect(lock != nil)
        try await store.write { _ = try $0.createNode() }
        try await mac.whileServing {
            let command = Task { try await mac.run(["retire", "g", "--force"]) }
            try await eventually { try await isAsked(store) }
            lock = nil
            let (status, text) = try await command.value
            #expect(status == 0, "\(text)")
            #expect(text.contains(
                "1 change is not sent, and lost if this device is erased before it rejoins. "
                    + "As far as this device knows, everything else was sent to \(mac.place); --force "
                    + "didn't check that."), "\(text)")
            #expect(try await store.unsentChanges().count == 1)
            #expect(try await mac.run(["rejoin", "g"]).status == 0)
            try await eventually { try await store.unsentChanges().count == 0 }
        }
    }

    /// The app marks it while it has the lock, for which the service waits.
    @Test func runsNoEngineOnAGraphThatIsRemoved() async throws {
        let (mac, store) = try await synced(patience: .seconds(3_600))
        var lock = try await EngineLock.tryAcquire(graph: store.directory)
        #expect(lock != nil)
        try await mac.whileServing {
            try await eventually { mac.log.contains("Waiting for \(mac.path("g")): another program") }
            try await store.setMaintenance(.removing)
            lock = nil
            try await eventually { mac.log.contains("(graph-in-maintenance: removing)") }
        }
        #expect(mac.log.split(separator: "\n").count { $0.hasPrefix("Syncing ") } == 1, "\(mac.log)")
        let status = try await mac.run(["status", "g"])
        #expect(status.status == 1)
        #expect(status.text.contains("(graph-in-maintenance: removing)"), "\(status.text)")
    }

    private func isAsked(_ store: LogStore) async throws -> Bool {
        let state = try await store.syncState()
        let retirement = try await store.retirement(of: state.device)
        return state.isRejoinRequested || retirement?.isRequested == true
    }

    @Test(arguments: [["retire", "g", "--force"], ["rejoin", "g"]])
    func interruptedRequest(words: [String]) async throws {
        try await withBusyEngine { mac, store, lock in
            defer { withExtendedLifetime(lock) {} }
            let device = try await store.deviceID()
            let command = Task { try await mac.run(words) }
            try await eventually { try await isAsked(store) }
            command.cancel()
            let (status, text) = try await command.value
            #expect(status == 130)
            #expect(text.contains("Waiting for the sync service\n"), "\(text)")
            #expect(text.contains("The request was taken back, and nothing was done (interrupted)"))
            #expect(try await !isAsked(store))
            let state = try await store.syncState()
            #expect(state.device == device && !state.isRetired)
        }
    }

    /// A device that can't be updated any more is a usual reason to retire it. The engine starts
    /// with a bucket that a newer program has written to.
    @Test(arguments: [["ops"], ["status"], ["directory"], ["ops", "status", "directory"]])
    func retiresBesideANewerProgram(_ newer: [String]) async throws {
        var devices: (Mac, LogStore, Mac, LogStore)?
        try await pair { devices = ($0, $1, $2, $3) }
        let (mac, one, other, two) = try #require(devices)
        let id = try await one.deviceID(), graph = try await one.graphID()
        let key = try #require(await mac.keys.items(of: graph).values.first)
        let keys = GraphKeys(graph: graph, key: try #require(GraphKey(bytes: key)))
        let bucket = FileSystemObjectStore(directory: mac.bucketURL.appending(path: "b"))
        func put(_ path: String, _ content: Data) async throws {
            _ = try await bucket.put("p/\(graph.hex)/\(path)", .data(content))
        }
        for part in newer {
            if part == "ops" {
                try await put("ops/v2/x", Data([1]))
            } else {
                let name = part == "status" ? ObjectName.status(.random()) : .directory
                try await put(name.path, try keys.seal(Data([0x82, 0x02, 0xff]), as: name))
            }
        }

        try await mac.whileServing {
            let refused = try await mac.run(["retire", "g"])
            #expect(refused.status == 1)
            #expect(refused.text.contains(
                "or use `ge sync retire \(mac.path("g")) --force`, which says what it couldn't check "
                    + "(upgrade-needed)"), "\(refused.text)")
            #expect(try await !one.syncState().isRetired)

            let retired = try await mac.run(["retire", "g", "--force"])
            #expect(retired.status == 0, "\(retired.text)")
            #expect(retired.text.contains("--force didn't check that"), "\(retired.text)")
            #expect(try await one.syncState().isRetired)
        }
        try await other.whileServing {
            try await eventually {
                try await two.devices().first { $0.device == id }?.retired?.by == id
            }
        }
    }

    @Test func interruptedBeforeTheListing() async throws {
        try await withBusyEngine { mac, store, lock in
            defer { withExtendedLifetime(lock) {} }
            let command = Task { try await mac.run(["retire", "g"]) }
            try await eventually { try await store.syncState().lastListing == nil }
            command.cancel()
            let (status, text) = try await command.value
            #expect(status == 130)
            #expect(text.contains("The request was taken back, and nothing was done (interrupted)"))
            #expect(try await !isAsked(store))
        }
    }

    /// Also after the user has dismissed the notice of it.
    @Test func statusWhileTheBucketLacksAChange() async throws {
        let (mac, store) = try await synced(patience: .seconds(1))
        var missing = MissingChanges()
        (missing.changes, missing.count) = (RangeSet(1..<2), 1)
        try await store.recordListing(missing: missing, needsUpgrade: false)
        _ = try await store.dismissNotices()
        let text = try await mac.run(["status", "g"]).text
        #expect(text.contains(", the bucket lacks 1 change that it holds\n"), "\(text)")
        #expect(!text.contains("everything is sent") && !text.contains("not sent"), "\(text)")

        let id = try await store.deviceID()
        var own = try #require(try await store.devices().first { $0.device == id })
        own.retired = .init(wall: 1, by: id)
        try await store.record(own)
        let retired = try await mac.run(["status", "g"]).text
        #expect(retired.contains("(after `ge sync rejoin "), "\(retired)")
    }

    /// The engine may be writing the status at the interruption.
    @Test func interruptedDuringTheWrite() async throws {
        try await withBusyEngine { mac, store, lock in
            defer { withExtendedLifetime(lock) {} }
            let command = Task { try await mac.run(["retire", "g", "--force"]) }
            try await eventually { try await isAsked(store) }
            try await store.beginRetirement(
                of: try await store.deviceID(), isStopped: { false })
            command.cancel()
            let (status, text) = try await command.value
            #expect(status == 130)
            #expect(text.contains("(retirement-unconfirmed)"), "\(text)")
            #expect(!text.contains("nothing was done"))
        }
    }

    /// The index by which the engine finds what to send lacks a change, or is missing.
    @Test func statusCountsWhatTheIndexLacks() async throws {
        let (mac, store) = try await synced(patience: .seconds(1))
        try await store.write { _ = try $0.createNode() }
        let database = try LogStore.openDatabase(in: store.directory, create: false)
        try database.execute(
            """
            CREATE TEMP TABLE kept AS SELECT * FROM sqlite_schema WHERE name = 'change_not_sent';
            CREATE TEMP TABLE unsent AS SELECT n FROM change WHERE not_sent = 1;
            UPDATE change SET not_sent = 0;
            PRAGMA writable_schema = ON; DELETE FROM sqlite_schema WHERE name = 'change_not_sent';
            PRAGMA writable_schema = RESET;
            UPDATE change SET not_sent = 1 WHERE n IN (SELECT n FROM unsent);
            PRAGMA writable_schema = ON; INSERT INTO sqlite_schema SELECT * FROM kept;
            PRAGMA writable_schema = RESET
            """)
        #expect(try await store.unsentChanges().count == 0)
        for _ in 0..<2 {
            let text = try await mac.run(["status", "g"]).text
            #expect(text.contains(", 1 change not sent"), "\(text)")
            #expect(!text.contains("everything is sent"), "\(text)")
            try database.execute("DROP INDEX IF EXISTS change_not_sent")
        }
    }

    /// What isn't sent keeps this device from being retired, and the user sees it.
    @Test func waitsForChanges() async throws {
        try await withBusyEngine(patience: .seconds(1)) { mac, store, lock in
            defer { withExtendedLifetime(lock) {} }
            try await store.write { _ = try $0.createNode() }
            let (status, text) = try await mac.run(["retire", "g"])
            #expect(status == 1)
            #expect(text.contains("1 change is still to be sent\n"), "\(text)")
            #expect(text.contains("This device wasn't retired, since 1 change is not uploaded yet"))
            #expect(text.contains("(changes-not-sent)"))
            let stuck = try await mac.run(["rejoin", "g"])
            #expect(stuck.status == 1)
            #expect(stuck.text.contains("No answer came, so the request was taken back"))
            #expect(try await !isAsked(store))
        }
    }

    /// The last complete listing didn't find a change in the bucket that this device holds.
    @Test func refusesWhileTheBucketLacksChanges() async throws {
        try await withBusyEngine { mac, store, lock in
            defer { withExtendedLifetime(lock) {} }
            var missing = MissingChanges()
            (missing.changes, missing.count) = (RangeSet(1..<2), 1)
            try await store.recordListing(missing: missing, needsUpgrade: false)
            let (status, text) = try await mac.run(["retire", "g"])
            #expect(status == 1)
            #expect(text.contains(
                "This device wasn't retired, since the bucket lacks 1 change that this device holds, "
                    + "maybe as the only one. `ge sync repair "), "\(text)")
            #expect(text.contains(
                "` sends what the bucket lacks. With --force it is retired without that "
                    + "(changes-missing)"), "\(text)")
            #expect(try await !isAsked(store))
        }
    }

    /// The graph is paused before the engine gets to the request.
    @Test func pausedMeanwhile() async throws {
        try await withBusyEngine { mac, store, lock in
            let command = Task { try await mac.run(["rejoin", "g"]) }
            try await eventually { try await isAsked(store) }
            try mac.configuration.change { $0.graphs[0].pausedSince = .now }
            // The engine would look again.
            try await store.write { _ = try $0.createNode() }
            let (status, text) = try await command.value
            withExtendedLifetime(lock) {}
            #expect(status == 1)
            #expect(text.contains("(graph-paused)"), "\(text)")
            #expect(try await !isAsked(store))
        }
    }

    // MARK: The service

    /// A paused entry whose directory is gone is no problem, and a broken file changes nothing.
    @Test func serviceFollowsTheConfiguration() async throws {
        let mac = Mac()
        let store = try await mac.create("g")
        try mac.configuration.change {
            $0.set(GraphConfiguration(
                directory: mac.path("gone"),
                ConfiguredGraph(
                    testGraph, remote: RemoteOptions(endpoint: "file:///x", bucket: "b", prefix: "p"),
                    pausedSince: .now)))
        }
        try await mac.whileServing {
            _ = try await mac.run(["add", "g"] + mac.remote)
            // It has the lock a moment before, and then reads the configuration again.
            try await eventually { mac.log.contains("Syncing \(mac.path("g"))\n") }
            #expect(!mac.log.contains("gone"))
            let good = try Data(contentsOf: mac.configuration.url)
            try Data("{".utf8).write(to: mac.configuration.url)
            try await eventually { mac.log.contains("The graphs go on as they were: ") }
            #expect(try EngineLock.isHeld(graph: store.directory))
            // The entry goes.
            try good.write(to: mac.configuration.url)
            try mac.configuration.change { $0.graphs.removeAll { $0.directory == mac.path("g") } }
            try await eventually { try !EngineLock.isHeld(graph: store.directory) }
            // One that isn't paused is tried again, and says so once.
            _ = try await mac.run(["add", "g"] + mac.remote)
            try mac.configuration.change { $0.graphs[0].pausedSince = nil }
            try await eventually { mac.log.contains("Can't sync \(mac.path("gone"))") }
            try await eventually { try EngineLock.isHeld(graph: store.directory) }
        }
        #expect(mac.log.components(separatedBy: "Can't sync").count == 2)
        #expect(mac.log.hasSuffix("Stopped\n"))
    }

    /// A recovery can take long, and edits of the other graphs would wait for it.
    @Test func recoveryStopsOnlyItsGraph() async throws {
        let mac = Mac()
        let one = try await mac.create("one"), two = try await mac.create("two")
        for name in ["one", "two"] { _ = try await mac.run(["add", name] + mac.remote) }
        func starts(_ name: String) -> Int {
            mac.log.components(separatedBy: "Syncing \(mac.path(name))\n").count - 1
        }
        try await mac.whileServing {
            try await eventually { starts("one") == 1 && starts("two") == 1 }
            // As a recovery does before it begins.
            try mac.configuration.change { $0.graphs[0].recoveries = [RecoveryMark(.rebuild)] }
            try await eventually { try !EngineLock.isHeld(graph: one.directory) }
            #expect(try EngineLock.isHeld(graph: two.directory))
            try await two.write { _ = try $0.createNode() }
            try await eventually { try await two.unsentChanges().count == 0 }
            #expect(try !EngineLock.isHeld(graph: one.directory))
            try mac.configuration.change { $0.graphs[0].recoveries = [] }
            try await eventually { starts("one") == 2 }

            #expect(try await mac.run(["rebuild", "one"]).status == 0)
            try await eventually { starts("one") == 3 }
            #expect(!mac.log.contains("Stopped syncing \(mac.path("two"))"))
        }
        #expect(starts("two") == 1)
    }

    /// An engine that was stopped for this couldn't start again before somebody unlocks the
    /// device, although it has the credentials that it needs.
    @Test func credentialsThatCannotBeRead() async throws {
        let bucket = InMemoryObjectStore(), credentials = LockableCredentialStore()
        let mac = Mac {
            $0.credentials = credentials
            $0.bucket = { _, stored in
                _ = try stored()
                return bucket
            }
        }
        let id = BucketID(endpoint: "https://e.example", bucket: "b")
        credentials.save(S3Credentials(accessKeyID: "AK", secretAccessKey: "one"), for: id)
        let store = try await mac.create("g")
        _ = try await mac.run(
            ["add", "g", "--endpoint", id.endpoint, "--bucket", id.bucket, "--prefix", "p"])
        try await mac.whileServing {
            try await eventually { try await store.unsentChanges().count == 0 }
            credentials.isLocked.withLock { $0 = true }
            try await eventually {
                mac.log.contains("Can't read the credentials for bucket b: ")
            }
            #expect(mac.log.contains("(keychain-not-available, OSStatus -25308)"))
            try await store.write { _ = try $0.createNode() }
            try await eventually { try await store.unsentChanges().count == 0 }
            #expect(!mac.log.contains("Stopped syncing"))

            // New ones count as soon as they can be read.
            credentials.save(S3Credentials(accessKeyID: "AK", secretAccessKey: "two"), for: id)
            credentials.isLocked.withLock { $0 = false }
            try await eventually {
                mac.log.components(separatedBy: "Syncing \(mac.path("g"))\n").count == 3
            }
        }
        #expect(!mac.log.contains("Can't sync"))
    }

    /// Nobody posts a notification: a program was killed before that, or an editor wrote the
    /// file, in place or by replacing it.
    @Test(arguments: [false, true]) func watchesTheConfiguration(canNotify: Bool) async throws {
        let mac = Mac {
            $0.notifications = {
                canNotify ? AsyncStream(Void.self, { _ in }) : AsyncStream { $0.finish() }
            }
        }
        let store = try await mac.create("g")
        let file = mac.configuration.url
        func edit(replacing: Bool, _ change: (inout ServiceConfiguration) -> Void) throws {
            var configuration = try mac.configuration.load()
            change(&configuration)
            let encoder = JSONEncoder()
            encoder.dateEncodingStrategy = .iso8601
            try encoder.encode(configuration).write(to: file, options: replacing ? .atomic : [])
        }
        try await mac.whileServing {
            _ = try await mac.run(["add", "g"] + mac.remote)
            for replacing in [true, false, true, false] {
                try await eventually { try EngineLock.isHeld(graph: store.directory) }
                try edit(replacing: replacing) { $0.graphs[0].pausedSince = .now }
                try await eventually { try !EngineLock.isHeld(graph: store.directory) }
                try edit(replacing: replacing) { $0.graphs[0].pausedSince = nil }
            }
            try await eventually { try EngineLock.isHeld(graph: store.directory) }
            try edit(replacing: true) { $0.graphs = [] }
            try await eventually { try !EngineLock.isHeld(graph: store.directory) }
        }
        #expect(mac.log.contains("(no-notifications)") == !canNotify)
    }

    /// The service hears of nothing here, and reads the entry itself once it has the lock.
    @Test func pausedWhileTheServiceWaits() async throws {
        let silent = AsyncStream<Void>.makeStream()
        let mac = Mac {
            $0.notifications = { silent.stream }
            $0.fileChanges = { _ in AsyncStream(Void.self, { _ in }) }
        }
        let store = try await mac.create("g")
        _ = try await mac.run(["add", "g"] + mac.remote)
        var lock = try await EngineLock.tryAcquire(graph: store.directory)
        #expect(lock != nil)
        try await mac.whileServing {
            try await eventually { mac.log.contains("Waiting for \(mac.path("g")): another program") }
            try mac.configuration.change { $0.graphs[0].pausedSince = .now }
            lock = nil
            try await eventually { mac.log.contains("Another program has changed \(mac.path("g"))") }
            #expect(!mac.log.contains("Syncing \(mac.path("g"))"))
            try mac.configuration.change { $0.graphs[0].pausedSince = nil }
            silent.continuation.yield()
            try await eventually { mac.log.contains("Syncing \(mac.path("g"))") }
        }
    }

    /// The service looks again once it finds that the entry has changed, and after an engine
    /// that it stopped, though nothing tells it of either change.
    @Test(arguments: [false, true]) func changedWithoutNews(whileStopping: Bool) async throws {
        let news = AsyncStream<Void>.makeStream()
        let sleeps = Mutex(0)
        let regions = Mutex<[String?]>([])
        let mac = Mac {
            $0.bucket = { [open = $0.bucket] remote, credentials in
                regions.withLock { $0.append(remote.region) }
                return try open(remote, credentials)
            }
            $0.notifications = { news.stream }
            $0.fileChanges = { _ in AsyncStream(Void.self, { _ in }) }
            $0.sleep = { _ in sleeps.withLock { $0 += 1 } }
            $0.errorOutput = { [configuration = $0.configuration, output = $0.output] in
                output($0)
                guard $0.hasPrefix("Stopped syncing") else { return }
                do {
                    try configuration.change { $0.graphs[0].pausedSince = nil }
                } catch { Issue.record(error) }
            }
        }
        let store = try await mac.create("g")
        _ = try await mac.run(["add", "g"] + mac.remote)
        regions.withLock { $0 = [] }
        var lock = whileStopping ? nil : try await EngineLock.tryAcquire(graph: store.directory)
        func starts() -> Int { mac.log.components(separatedBy: "Syncing \(mac.path("g"))\n").count - 1 }
        try await mac.whileServing {
            if whileStopping {
                try await eventually { starts() == 1 }
                try mac.configuration.change { $0.graphs[0].pausedSince = .now }
                news.continuation.yield()
                try await eventually { starts() == 2 }
            } else {
                try await eventually { mac.log.contains("Waiting for \(mac.path("g")): another program") }
                #expect(lock != nil)
                try mac.configuration.change { $0.graphs[0].region = "r" }
                lock = nil
                try await eventually { starts() == 1 }
                // No engine began with the entry as it was.
                #expect(regions.withLock { $0 } == ["r"])
            }
        }
        #expect(sleeps.withLock { $0 } == 0)
    }

    /// The change comes while the service registers, which is before it reads the file, so nothing
    /// has to tell it.
    @Test func changedWhileTheServiceRegisters() async throws {
        let mac = Mac {
            $0.notifications = { [configuration = $0.configuration] in
                do {
                    try configuration.change { $0.graphs[0].pausedSince = nil }
                } catch { Issue.record(error) }
                return AsyncStream(Void.self, { _ in })
            }
            $0.fileChanges = { _ in AsyncStream(Void.self, { _ in }) }
        }
        _ = try await mac.create("g")
        _ = try await mac.run(["add", "g"] + mac.remote)
        try mac.configuration.change { $0.graphs[0].pausedSince = .now }
        try await mac.whileServing {
            try await eventually { mac.log.contains("Syncing \(mac.path("g"))\n") }
        }
    }

    /// Only an update of this program helps, so the service doesn't try again by itself.
    @Test func newerDatabaseWaitsForNews() async throws {
        let news = AsyncStream<Void>.makeStream()
        let sleeps = Mutex(0)
        let mac = Mac {
            $0.notifications = { news.stream }
            $0.fileChanges = { _ in AsyncStream(Void.self, { _ in }) }
            $0.sleep = { _ in
                sleeps.withLock { $0 += 1 }
                try await Task.sleep(for: .milliseconds(100))
            }
        }
        let store = try await mac.create("g")
        _ = try await mac.run(["add", "g"] + mac.remote)
        func starts() -> Int { mac.log.components(separatedBy: "Syncing \(mac.path("g"))\n").count - 1 }
        try await mac.whileServing {
            try await eventually { starts() == 1 }
            // Only for the engine. The service could work off news only after the version is back.
            let version = try await store.setVersion(1_000)
            await store.announceChange()
            try await eventually { mac.log.contains("(newer-database)") }
            try await eventually { try !EngineLock.isHeld(graph: store.directory) }
            try await store.setVersion(version)
            try await Task.sleep(for: .milliseconds(500))
            #expect(starts() == 1)
            news.continuation.yield()
            try await eventually { starts() == 2 }
        }
        #expect(sleeps.withLock { $0 } == 0)
        #expect(mac.log.components(separatedBy: "Can't sync").count == 2, "\(mac.log)")
    }

    /// The service hasn't heard of the pause yet, so its engine still runs. It carries out no
    /// request then.
    @Test func pausedBeforeTheServiceHears() async throws {
        let mac = Mac {
            $0.notifications = { AsyncStream(Void.self, { _ in }) }
            $0.fileChanges = { _ in AsyncStream(Void.self, { _ in }) }
        }
        let store = try await mac.create("g")
        _ = try await mac.run(["add", "g"] + mac.remote)
        try await mac.whileServing {
            try await eventually { try await store.unsentChanges().count == 0 }
            let device = try await store.deviceID()
            try mac.configuration.change { $0.graphs[0].pausedSince = .now }
            try await store.requestRejoin(of: device)
            // Once this is sent, the engine has looked.
            try await store.write { _ = try $0.createNode() }
            try await eventually { try await store.unsentChanges().count == 0 }
            #expect(try await store.deviceID() == device)
            #expect(try await isAsked(store))
        }
    }

    /// Another command joins the graph while this one begins, and the user pauses it.
    @Test func pausedDuringAnotherJoin() async throws {
        let id = GraphID.random()
        let mac = Mac { context in
            let (configuration, root) = (context.configuration, context.workingDirectory)
            context.bucket = { remote, _ in
                let directory = root.appending(path: "new", directoryHint: .isDirectory)
                _ = try LogStore.create(
                    at: directory, mode: .synced, graph: id, remote: remote.remote,
                    isJoining: true, options: .test)
                try configuration.change {
                    $0.set(GraphConfiguration(
                        directory: realPath(directory.path),
                        ConfiguredGraph(id, remote: remote, pausedSince: .now)))
                }
                return InMemoryObjectStore()
            }
        }
        let (status, text) = try await mac.run(["join", "new", id.hex] + mac.remote)
        #expect(status == 0)
        #expect(text.contains("\(mac.path("new")) is a new device of graph"), "\(text)")
        #expect(text.contains("(graph-paused)"))
        #expect(try mac.configuration.load().graphs.map(\.isPaused) == [true])
    }

    /// The service makes nothing where there is no graph, so the join can be repeated.
    @Test func interruptedJoinBesideTheService() async throws {
        let mac = Mac(), other = Mac(bucketOf: mac)
        let id = try await mac.create("g").graphID().hex
        _ = try await mac.run(["add", "g"] + mac.remote)
        try await mac.whileServing {
            try await eventually { try await mac.store("g").unsentChanges().count == 0 }
        }
        let directory = other.root.appending(path: "g", directoryHint: .isDirectory)
        try FileManager.default.createDirectory(at: directory, withIntermediateDirectories: true)
        try Data().write(to: directory.appending(path: "graph.sqlite3"))
        try other.configuration.change {
            $0.set(GraphConfiguration(
                directory: other.path("g"),
                ConfiguredGraph(
                    testGraph, remote: RemoteOptions(
                        endpoint: mac.bucketURL.absoluteString, bucket: "b", prefix: "p"))))
        }
        try await other.whileServing {
            try await eventually { other.log.contains("Can't sync \(other.path("g"))") }
            #expect(try FileManager.default.contentsOfDirectory(atPath: directory.path)
                .allSatisfy { $0.hasPrefix("graph.sqlite3") })
            let join = try await other.run(["join", "g", id])
            #expect(join.status == 0, "\(join.text)")
            // The command itself waits only a second for an engine to begin.
            try await eventually { try await other.store("g").syncState().maintenance == nil }
            let again = try await other.run(["join", "g", id])
            #expect(again.status == 0, "\(again.text)")
            #expect(again.text.contains("is a device already of graph \(id)"), "\(again.text)")
        }
    }

    /// Whatever could end the request, or would sync the graph where it was, refuses until the
    /// service has done the step. That starts one engine, which the step doesn't stop.
    @Test(arguments: [false, true]) func serviceDoesTheStep(isLocal: Bool) async throws {
        let sleeps = Mutex(0)
        let mac = Mac { $0.sleep = { _ in sleeps.withLock { $0 += 1 } } }
        let store = try await mac.create("g")
        if !isLocal { _ = try await mac.run(["add", "g"] + mac.remote) }
        let state = try await store.syncState()
        let target = GraphID.random()
        let key = GraphKeys(graph: target, key: try GraphKey.random())
        await mac.keys.add(key)
        let remote = RemoteOptions(endpoint: mac.bucketURL.absoluteString, bucket: "b", prefix: "q")
        var entry = ConfiguredGraph(target, remote: remote)
        entry.origin = GraphOrigin(
            .merge(key: key.id), from: state.place, to: entry.place, device: state.device)
        try mac.configuration.change { [entry] in
            $0.graphs = [GraphConfiguration(directory: mac.path("g"), entry)]
        }
        var refused = [["add", "g"], ["join", "--merge", "g", testGraph.hex, "--yes"] + mac.remote]
        refused += isLocal ? [["add", "g"] + mac.remote]
            : [["repair", "g"], ["rejoin", "g"], ["retire", "g"]]
        for words in refused {
            let (status, text) = try await mac.run(words)
            #expect(status == 1 && text.contains("(move-pending)"), "\(words): \(text)")
        }
        #expect(try mac.configuration.load().graphs.map(\.graph) == [entry])
        #expect(try await store.syncState().isPlace(of: state))
        let status = try await mac.run(["status", "g"]).text
        #expect(status.contains("a merge of this graph, \(state.graph.hex)"), "\(status)")
        #expect(status.contains("(move-pending)") && !status.contains("ge sync add"), "\(status)")

        try await mac.whileServing {
            try await eventually { mac.log.contains("Syncing \(mac.path("g"))\n") }
            #expect(try await store.syncState().place == entry.place)
            entry.origin = nil
            #expect(try mac.configuration.load().graphs.map(\.graph) == [entry])
            // The engine of this one says when the service has read the file again.
            _ = try await mac.create("h")
            _ = try await mac.run(["add", "h"] + mac.remote)
            try await eventually { mac.log.contains("Syncing \(mac.path("h"))\n") }
        }
        #expect(mac.log.components(separatedBy: "Syncing \(mac.path("g"))\n").count == 2, "\(mac.log)")
        #expect(sleeps.withLock { $0 } == 0)
    }

    /// The service starts nothing before the user goes on, and the status says what it takes.
    @Test func pausedMergeWaitsForResume() async throws {
        let (mac, store) = try await configured()
        let state = try await store.syncState()
        try mac.configuration.change {
            let place = $0.graphs[0].graph.place
            $0.graphs[0].prefix = "q"
            $0.graphs[0].pausedSince = .now
            $0.graphs[0].origin = GraphOrigin(
                .move, from: place, to: $0.graphs[0].graph.place, device: state.device)
        }
        let status = try await mac.run(["status", "g"]).text
        #expect(status.contains(
            "isn't finished yet. `ge sync resume \(mac.path("g"))` starts syncing again, which finishes it"))
        try await mac.whileServing {
            _ = try await mac.create("h")
            _ = try await mac.run(["add", "h"] + mac.remote)
            try await eventually { mac.log.contains("Syncing \(mac.path("h"))\n") }
            #expect(try await store.syncState().place == state.place)
            let resumed = try await mac.run(["resume", "g"])
            #expect(resumed.status == 0)
            #expect(resumed.text.contains("The move that waits ends"), "\(resumed.text)")
            try await eventually { try await store.syncState().remote?.prefix == "q" }
        }
        #expect(try mac.configuration.load().graph(directory: mac.path("g"))?.origin == nil)
    }

    /// The directory is taken to another path while its move or merge waits. There it isn't synced
    /// with the place that it was to leave, and the same can be asked for there.
    @Test(arguments: [false, true], [false, true])
    func takenAwayWhileItWaits(isMerge: Bool, isMovedBack: Bool) async throws {
        let (mac, store) = try await configured()
        let state = try await store.syncState(), other = Mac(bucketOf: mac)
        let target = [mac.remote.dropLast(), ["q"]].joined()
        // The other graph is in the bucket already.
        let graph = isMerge ? try await other.create("h").graphID() : state.graph
        if isMerge {
            _ = try await other.run(["add", "h"] + target)
            try await other.whileServing {
                try await eventually { try await other.store("h").unsentChanges().count == 0 }
            }
        }
        let words = { (name: String) in
            (isMerge ? ["join", "--merge", name, graph.hex] : ["repair", name]) + target + ["--yes"]
        }
        try await mac.whileServing {
            try await eventually { try await store.unsentChanges().count == 0 }
        }
        let key = isMerge ? try await other.store("h").syncState().key : nil
        try mac.configuration.change {
            let from = $0.graphs[0].graph.place
            ($0.graphs[0].graphID, $0.graphs[0].prefix) = (graph, "q")
            $0.graphs[0].origin = GraphOrigin(
                key.map { .merge(key: $0) } ?? .move,
                from: from, to: $0.graphs[0].graph.place, device: state.device)
        }
        let before = try mac.configuration.load()
        try FileManager.default.moveItem(atPath: mac.path("g"), toPath: mac.path("moved"))
        for command in [
            ["add", "moved"], ["add", "moved"] + mac.remote, ["add", "moved"] + target,
            ["join", "moved", state.graph.hex] + mac.remote,
        ] {
            let (status, text) = try await mac.run(command)
            #expect(status == 1 && text.contains("(move-pending)"), "\(command): \(text)")
            #expect(text.contains("The configuration of \(mac.path("g")) asks for a m"), "\(text)")
            let way = isMerge ? "join --merge \(mac.path("moved")) \(graph.hex)"
                : "repair \(mac.path("moved"))"
            #expect(text.contains("Run `ge sync \(way) --endpoint "), "\(text)")
        }
        // Nor does a new graph take the old path, whose entry is all that knows of the request.
        for command in [["status", "g"], ["join", "g", state.graph.hex] + mac.remote] {
            let (status, text) = try await mac.run(command)
            #expect(status == 1 && text.contains("(move-pending)"), "\(text)")
            #expect(text.contains("There is no graph at \(mac.path("g"))"), "\(text)")
            #expect(text.contains("asks for a \(isMerge ? "merge" : "move") of this graph"), "\(text)")
            #expect(text.contains("move it back"), "\(text)")
        }
        #expect(!FileManager.default.fileExists(atPath: mac.path("g")))
        #expect(try mac.configuration.load().withoutAGraph == [])
        // Who wants to look at the old place first isn't sent to what is refused.
        let asked = try await mac.run(words("moved").dropLast(), answers: ["n"])
        #expect(asked.status == 1 && asked.text.contains("(declined)"), "\(asked.text)")
        #expect(asked.text.contains("waits at \(mac.path("g")), where it was. If the directory is moved "
            + "back there, that goes on, as it was asked for (move-pending)"), "\(asked.text)")
        #expect(!asked.text.contains("ge sync add"), "\(asked.text)")
        #expect(try mac.configuration.load() == before)
        #expect(try await mac.store("moved").syncState().isPlace(of: state))

        // Both that the messages name works, and leaves nothing that asks for more.
        let name = isMovedBack ? "g" : "moved"
        if isMovedBack {
            try FileManager.default.moveItem(atPath: mac.path("moved"), toPath: mac.path("g"))
        } else {
            let again = try await mac.run(words("moved"))
            #expect(again.status == 0, "\(again.text)")
        }
        try await mac.whileServing {
            try await eventually {
                let now = try await mac.store(name).syncState()
                return now.place == GraphPlace(graph, SyncRemote(
                    endpoint: mac.bucketURL.absoluteString, bucket: "b", prefix: "q"))
                    && now.repair == nil
            }
        }
        let entry = try #require(try mac.configuration.load().graph(directory: mac.path(name)))
        #expect(entry.origin == nil && entry.graph.graph == graph)
        // It has another place or device now, so the old entry isn't about it any more.
        #expect(try await mac.run(["add", name]).status == 0)
    }

    /// A backup of a device that was still joining is put back while a move or a merge waits, and the
    /// request goes. Both ways that the message names lead on: back to the old place, where the join
    /// ends and the same can be asked for again, and to the new one as a new device.
    @Test(arguments: [false, true], [false, true])
    func unfinishedJoinWhileItWaits(isMerge: Bool, goesBack: Bool) async throws {
        let (mac, store) = try await configured()
        let old = try await store.graphID(), target = mac.remote.dropLast() + ["q"]
        let there = isMerge ? try await mac.create("h") : store
        if isMerge { _ = try await mac.run(["add", "h"] + target) }
        try await mac.whileServing {
            try await eventually {
                let left = (try await store.unsentChanges(), try await there.unsentChanges())
                return left.0.count == 0 && left.1.count == 0
            }
        }
        let graph = try await there.graphID(), key = try await there.syncState().key
        let device = Mac(bucketOf: mac)
        #expect(try await device.run(["join", "d", old.hex] + mac.remote).status == 0)
        // Until the command has closed the database, its files are SQLite's.
        try await eventually {
            !FileManager.default.fileExists(atPath: device.path("d") + "/graph.sqlite3-shm")
        }
        try FileManager.default.copyItem(atPath: device.path("d"), toPath: device.path("backup"))
        // What this device sent later is only in the old bucket.
        try await device.whileServing {
            let joined = try device.store("d")
            try await eventually { try await joined.historyProgress() == nil }
            try await joined.write { _ = try $0.createNode() }
            try await eventually { try await joined.unsentChanges().count == 0 }
        }
        let state = try await device.store("d").syncState()
        let nodes = try await device.store("d").nodes()
        try device.configuration.change {
            let from = $0.graphs[0].graph.place
            ($0.graphs[0].graphID, $0.graphs[0].prefix) = (graph, "q")
            $0.graphs[0].origin = GraphOrigin(
                isMerge ? .merge(key: try #require(key)) : .move, from: from,
                to: $0.graphs[0].graph.place, device: state.device)
        }
        try FileManager.default.moveItem(atPath: device.path("d"), toPath: device.path("later"))
        try FileManager.default.moveItem(atPath: device.path("backup"), toPath: device.path("d"))
        let backup = try device.store("d")
        if goesBack {
            // The same before the service has seen it.
            let before = try device.configuration.load()
            let (status, text) = try await device.run(["add", "d"] + (isMerge ? [] : mac.remote))
            #expect(status == 0 && text.contains("doesn't ask any more for a m"), "\(text)")
            #expect(try device.configuration.load().graphs[0].origin == nil)
            try device.configuration.change { $0 = before }
        }
        try await device.whileServing {
            try await eventually {
                try await backup.syncState().lastError?.contains("(remote-changed)") == true
            }
        }
        let text = try await device.run(["status", "d"]).text
        #expect(try await backup.maintenance() == .joining)
        #expect(try device.configuration.load().graphs[0].origin == nil)

        if goesBack {
            let add = (["add", device.path("d")] + mac.remote).joined(separator: " ")
            #expect(text.contains("`ge sync \(add)`"), "\(text)")
            // Where nobody can move a directory, this is the only way that the message names.
            let phone = SyncAdvice.app.adapted(
                text, of: URL(filePath: device.path("d")), hasTerminal: false)
            #expect(
                phone.contains(
                    "so the graph can't go there. Name the place that it syncs with again with "
                        + "“Change the storage” in the sync settings. The graph reads the rest of its "
                        + "history there, and can go to the other place after that (remote-changed)"),
                "\(phone)")
            // Nobody is asked, as without a terminal.
            let added = try await device.run(["add", "d"] + mac.remote)
            #expect(added.status == 0 && added.text.contains("Syncing \(device.path("d")) (graph "))
            try await device.whileServing {
                try await eventually { try await backup.historyProgress() == nil }
                #expect(try await backup.nodes() == nodes)
                let words = isMerge ? ["join", "--merge", "d", graph.hex] : ["repair", "d"]
                let again = try await device.run(words + target + ["--yes"])
                #expect(again.status == 0, "\(again.text)")
            }
            #expect(try await backup.nodes().isSuperset(of: nodes))
        } else {
            let pause = "`ge sync pause \(device.path("d"))`"
            #expect(
                text.contains(
                    "Otherwise stop its syncing with \(pause), quit the programs that have it open, "
                        + "move the directory away, and join"),
                "\(text)")
            if !isMerge {
                let moved = try await mac.whileServing {
                    try await mac.run(["repair", "g", "--yes"] + target)
                }
                #expect(moved.status == 0, "\(moved.text)")
            }
            try await device.whileServing {
                let paused = try await device.run(["pause", "d"])
                #expect(paused.status == 0, "\(paused.text)")
                try FileManager.default.moveItem(
                    atPath: device.path("d"), toPath: device.path("backup"))
                let joined = try await device.run(["join", "d", graph.hex] + target)
                #expect(joined.status == 0, "\(joined.text)")
                // The join's entry isn't paused, so nothing has to resume it.
                let new = try device.store("d")
                try await eventually { try await new.historyProgress() == nil }
            }
            let new = try device.store("d")
            #expect(try await new.nodes() == there.nodes())
        }
        let entry = try device.configuration.load().graphs[0]
        #expect(entry.origin == nil && entry.graphID == graph && entry.prefix == "q")
        #expect(try await device.store("d").syncState().place == entry.graph.place)
    }

    /// The directory holds another graph than its entry names. Nothing tells a backup from before a
    /// merge from a graph that the user means to sync here, so `add` asks.
    @Test(arguments: [false, true]) func asksAboutAnotherGraph(isLocal: Bool) async throws {
        let mac = Mac()
        let store = try await mac.create("g")
        if !isLocal {
            _ = try await mac.run(["add", "g"] + mac.remote)
            try await store.endFirstSync()
        }
        let state = try await store.syncState()
        let entry = ConfiguredGraph(testGraph, remote: RemoteOptions(
            endpoint: mac.bucketURL.absoluteString, bucket: "b", prefix: "q"))
        try mac.configuration.change {
            $0.graphs = [GraphConfiguration(directory: mac.path("g"), entry)]
        }
        for words in [["add", "g"], ["add", "g"] + mac.remote] {
            for answers in [nil, [""], ["n"]] as [[String]?] {
                let (status, text) = try await mac.run(words, answers: answers)
                #expect(status == 1, "\(text)")
                #expect(text.contains(answers == nil ? "(needs-confirmation)" : "(declined)"))
                #expect(text.contains("holds graph \(state.graph.hex), but its configuration names "
                    + "graph \(testGraph.hex)\n"), "\(text)")
                #expect(text.contains("  `ge sync join --merge \(mac.path("g")) \(testGraph.hex) "
                    + "--endpoint \(mac.bucketURL.absoluteString) --bucket b --prefix q`"), "\(text)")
            }
        }
        if !isLocal {
            // It would take the entry without a question.
            let (status, text) = try await mac.run(["join", "g", state.graph.hex] + mac.remote)
            #expect(status == 1 && text.contains("(remote-changed)"), "\(text)")
            #expect(text.contains("`ge sync add \(mac.path("g"))` says what can be done"), "\(text)")
        }
        #expect(try mac.configuration.load().graphs.map(\.graph) == [entry])
        #expect(try await store.syncState().isPlace(of: state))

        let (status, text) = isLocal ? try await mac.run(["add", "g"], answers: ["y"])
            : try await mac.run(["add", "g", "--yes"])
        #expect(status == 0 && text.contains("Syncing \(mac.path("g"))"), "\(text)")
        #expect(text.components(separatedBy: "holds graph").count == 2, "\(text)")
        // A synced one stays where it was, and a local one has only the entry's bucket to go by.
        let now = try await store.syncState()
        #expect(now.graph == state.graph && now.remote?.prefix == (isLocal ? "q" : "p"))
        #expect(try mac.configuration.load().graphs.map(\.graph.place) == [now.place])
        #expect(try await mac.run(["add", "g"]).status == 0)
    }

    /// Only a yes, or the options of another bucket, end what waits.
    @Test func addEndsARequest() async throws {
        let (mac, store) = try await configured()
        try await store.endFirstSync()
        let state = try await store.syncState()
        func setRequest(_ graph: GraphID) throws -> ConfiguredGraph {
            var entry = ConfiguredGraph(graph, remote: RemoteOptions(
                endpoint: mac.bucketURL.absoluteString, bucket: "b", prefix: "q"))
            entry.origin = GraphOrigin(
                graph == state.graph ? .move
                    : .merge(key: KeyID(uncheckedBytes: Data(repeating: 1, count: 16))),
                from: state.place, to: entry.place, device: state.device)
            try mac.configuration.change { [entry] in
                $0.graphs = [GraphConfiguration(directory: mac.path("g"), entry)]
            }
            return entry
        }
        func entry() throws -> ConfiguredGraph? { try mac.configuration.load().graphs.first?.graph }
        let target = Array(mac.remote.dropLast()) + ["q"]

        let merge = try setRequest(testGraph)
        for words in [["add", "g"], ["add", "g"] + target, ["add", "g"] + mac.remote] {
            let (status, text) = try await mac.run(words, answers: ["n"])
            #expect(status == 1 && text.contains("(move-pending)"), "\(text)")
            #expect(text.contains("A merge into the place that it names waits"), "\(text)")
            #expect(!text.contains("join --merge"), "\(text)")
            #expect(try entry() == merge)
        }
        let agreed = try await mac.run(["add", "g"], answers: ["yes"])
        #expect(agreed.status == 0 && agreed.text.contains("doesn't ask any more for a merge"), "\(agreed.text)")
        #expect(try entry()?.origin == nil && entry()?.place == state.place)

        let move = try setRequest(state.graph)
        for words in [["add", "g"], ["add", "g"] + target] {
            let (status, text) = try await mac.run(words)
            #expect(status == 0 && text.contains("(move-pending)"), "\(text)")
            #expect(!text.contains("doesn't ask any more"), "\(text)")
            #expect(try entry() == move)
        }
        // A join of what is here already doesn't end it either.
        let joined = try await mac.run(["join", "g", state.graph.hex] + mac.remote)
        #expect(joined.status == 1 && joined.text.contains("(move-pending)"), "\(joined.text)")
        #expect(try entry() == move)
        let (status, text) = try await mac.run(["add", "g"] + mac.remote)
        #expect(status == 0 && !text.contains("(move-pending)"), "\(text)")
        #expect(text.contains("doesn't ask any more for a move of this graph from"), "\(text)")
        #expect(try entry()?.origin == nil && entry()?.place == state.place)
        #expect(try await store.syncState().isPlace(of: state))
    }

    /// The switch to synced would give the database another device id, and the merge that waits would be
    /// forgotten.
    @Test func addKeepsTheMergeOfALocalGraph() async throws {
        let mac = Mac()
        let store = try await mac.create("g")
        let state = try await store.syncState()
        var entry = ConfiguredGraph(testGraph, remote: RemoteOptions(
            endpoint: mac.bucketURL.absoluteString, bucket: "b", prefix: "q"))
        entry.origin = GraphOrigin(
            .merge(key: KeyID(uncheckedBytes: Data(repeating: 1, count: 16))),
            from: state.place, to: entry.place, device: state.device)
        try mac.configuration.change { [entry] in
            $0.graphs = [GraphConfiguration(directory: mac.path("g"), entry)]
        }
        for words in [["add", "g", "--yes"], ["add", "g", "--yes"] + mac.remote] {
            let (status, text) = try await mac.run(words)
            #expect(status == 1 && text.contains("(move-pending)"), "\(text)")
            #expect(try mac.configuration.load().graphs.map(\.graph) == [entry])
            let now = try await store.syncState()
            #expect(now.mode == .local && now.device == state.device)
        }
    }

    /// The database is another device's, such as in a directory that was copied from there. The
    /// request goes, and nothing says that the graph went too.
    @Test func requestOfAnotherDatabase() async throws {
        let (mac, store) = try await configured()
        let state = try await store.syncState()
        try mac.configuration.change {
            let from = $0.graphs[0].graph.place
            $0.graphs[0].prefix = "q"
            $0.graphs[0].origin = GraphOrigin(
                .move, from: from, to: $0.graphs[0].graph.place,
                device: DeviceID(uncheckedBytes: Data(repeating: 9, count: 16)))
        }
        let place = try mac.configuration.load().graphs[0].graph.place
        try await mac.whileServing {
            try await eventually { mac.log.contains("stays where it was") }
        }
        #expect(!mac.log.contains("\(mac.path("g")) is \(place) now"), "\(mac.log)")
        #expect(try mac.configuration.load().graphs[0].origin == nil)
        #expect(try await store.syncState().isPlace(of: state))
    }

    /// Another program names yet another graph while the user is asked, or asks for the merge. The
    /// answer isn't about that.
    @Test(arguments: ["graph", "request"]) func addAsksAgain(change: String) async throws {
        let asked = Mutex(0), merge = Mutex<GraphOrigin?>(nil)
        let mac = Mac {
            let configuration = $0.configuration
            $0.readLine = { _ in
                guard asked.withLock({ $0 += 1; return $0 }) == 1 else { return "n" }
                // (waits for good if the command holds the lock)
                try! configuration.change {
                    if change == "graph" {
                        $0.graphs[0].graphID = GraphID(uncheckedBytes: Data(repeating: 5, count: 16))
                    } else {
                        $0.graphs[0].origin = merge.withLock { $0 }
                    }
                }
                return "y"
            }
        }
        let store = try await mac.create("g")
        _ = try await mac.run(["add", "g"] + mac.remote)
        let state = try await store.syncState()
        try mac.configuration.change { $0.graphs[0].graphID = testGraph }
        let place = try mac.configuration.load().graphs[0].graph.place
        merge.withLock {
            $0 = GraphOrigin(
                .merge(key: KeyID(uncheckedBytes: Data(repeating: 1, count: 16))),
                from: state.place, to: place, device: state.device)
        }
        let (status, text) = try await mac.run(["add", "g"], answers: [])
        #expect(status == 1 && text.contains("(declined)"), "\(text)")
        #expect(asked.withLock { $0 } == 2)
        let entry = try mac.configuration.load().graphs[0].graph
        #expect(entry.graph != state.graph)
        #expect((entry.origin != nil) == (change == "request"))
    }

    /// The request is about another device of the graph, and can't be removed at first. No engine runs
    /// until then, since it would do nothing, and the service tries the start again after its pause.
    @Test func serviceRemovesTheRequestOfAnotherDatabase() async throws {
        let pauses = Mutex<[Duration]>([]), isFixed = Mutex(false)
        let (mac, store) = try await configured {
            let support = $0.configuration.url.deletingLastPathComponent().path
            $0.sleep = { time in
                pauses.withLock { $0.append(time) }
                if pauses.withLock({ $0.count }) == 3 {
                    chmod(support, 0o700)
                    isFixed.withLock { $0 = true }
                }
            }
        }
        // This also makes what the service needs beside the file.
        try await mac.whileServing {
            try await eventually { try await store.unsentChanges().count == 0 }
        }
        try mac.configuration.change {
            let from = $0.graphs[0].graph.place
            $0.graphs[0].prefix = "q"
            $0.graphs[0].origin = GraphOrigin(
                .move, from: from, to: $0.graphs[0].graph.place, device: .random())
        }
        let support = mac.configuration.url.deletingLastPathComponent().path
        #expect(chmod(support, 0o500) == 0)
        defer { chmod(support, 0o700) }
        #expect(try await mac.run(["status", "g"]).text.contains("(move-pending)"))
        let before = mac.log
        try await mac.whileServing {
            // Nothing tells the service to look again.
            try await eventually(isTold: false) { try mac.configuration.load().graphs[0].origin == nil }
            try await eventually {
                try await store.syncState().lastError?.contains("(remote-changed)") == true
            }
        }
        #expect(isFixed.withLock { $0 })
        #expect(pauses.withLock { $0.prefix(3) } == [.seconds(30), .seconds(60), .seconds(120)])
        let log = mac.log.dropFirst(before.count)
        #expect(log.contains("Can't sync \(mac.path("g")), and will try again: "), "\(log)")
        #expect(log.components(separatedBy: "Syncing \(mac.path("g"))\n").count == 2, "\(log)")
        #expect(try mac.configuration.load().graphs[0].origin == nil)
        #expect(try await store.syncState().remote == mac.place)
    }

    /// The file can't be written when the step is done. The service removes the request while its
    /// engine runs, and goes on with that one, also if it has read the file just before that.
    @Test(arguments: [false, true]) func serviceRemovesTheRequestLater(hasReadIt: Bool) async throws {
        let credentials = HoldingCredentialStore()
        let (mac, store) = try await configured { $0.credentials = credentials }
        // This also makes what the service needs beside the file.
        try await mac.whileServing {
            try await eventually { try await store.unsentChanges().count == 0 }
        }
        let state = try await store.syncState()
        try mac.configuration.change {
            let from = $0.graphs[0].graph.place
            $0.graphs[0].prefix = "q"
            $0.graphs[0].origin = GraphOrigin(
                .move, from: from, to: $0.graphs[0].graph.place, device: state.device)
        }
        // With a field that a newer version may have written.
        let text = try String(contentsOf: mac.configuration.url, encoding: .utf8)
        try text.replacing("\"origin\" :", with: "\"future\" : 1, \"origin\" :")
            .write(to: mac.configuration.url, atomically: true, encoding: .utf8)
        let entry = try mac.configuration.load().graphs[0]
        // The service reads the credentials for this one after the file, and before it looks at its engines.
        try mac.configuration.change {
            $0.set(GraphConfiguration(
                directory: mac.path("missing"),
                ConfiguredGraph(
                    testGraph, remote: RemoteOptions(endpoint: "https://e.example", bucket: "b", prefix: "p"))))
        }
        let support = mac.configuration.url.deletingLastPathComponent().path
        let starts = mac.log.components(separatedBy: "Syncing \(mac.path("g"))\n").count
        #expect(chmod(support, 0o500) == 0)
        defer { chmod(support, 0o700) }
        try await mac.whileServing {
            try await eventually {
                let now = try await store.syncState()
                return now.place == entry.graph.place && now.repair == nil
            }
            #expect(try mac.configuration.load().graphs[0] == entry)
            #expect(mac.log.contains("couldn't be removed from the configuration"), "\(mac.log)")
            #expect(try EngineLock.isHeld(graph: store.directory))
            #expect(try await mac.run(["status", "g"]).text.contains("(move-pending)"))
            if hasReadIt {
                try await credentials.whileHolding {
                    #expect(chmod(support, 0o700) == 0)
                    // The engine has a cycle for this.
                    try await store.write { _ = try $0.createNode() }
                    try await eventually { mac.log.contains("Removed the request") }
                }
            } else {
                #expect(chmod(support, 0o700) == 0)
                // Everything is looked at again, as after any change that is posted.
                try await eventually {
                    DarwinNotification.post(ConfigurationFile.changedNotification)
                    return try mac.configuration.load().graphs[0].origin == nil
                }
            }
            var after = entry
            after.origin = nil
            #expect(try mac.configuration.load().graphs[0] == after)
            // The engine of this one says when the service has read the file again.
            _ = try await mac.create("h")
            _ = try await mac.run(["add", "h"] + mac.remote)
            try await eventually { mac.log.contains("Syncing \(mac.path("h"))\n") }
        }
        let log = mac.log
        #expect(log.components(separatedBy: "Syncing \(mac.path("g"))\n").count == starts + 1, "\(log)")
        #expect(log.components(separatedBy: "Removed the request").count == 2, "\(log)")
    }

    /// The same, but nothing can be read from the new bucket, as if its name were mistyped. Then the
    /// user has to take the graph elsewhere, which the request must not refuse.
    @Test func serviceRemovesTheRequestWithoutTheBucket() async throws {
        let bucket = InMemoryObjectStore(), mistyped = InMemoryObjectStore()
        let error = ObjectStoreError.http(
            status: 404, code: "NoSuchBucket", message: nil, request: "test")
        for request in [InMemoryObjectStore.Request.list, .get, .put, .head] {
            for _ in 0..<1_000 { await mistyped.inject(.init(request, error: error)) }
        }
        let (mac, store) = try await configured {
            $0.bucket = { remote, _ in remote.prefix == "q" ? mistyped : bucket }
            // For the look at the bucket that can't be read.
            $0.patience = .milliseconds(10)
        }
        try await mac.whileServing {
            try await eventually { try await store.unsentChanges().count == 0 }
        }
        let state = try await store.syncState()
        try mac.configuration.change {
            let from = $0.graphs[0].graph.place
            $0.graphs[0].prefix = "q"
            $0.graphs[0].origin = GraphOrigin(
                .move, from: from, to: $0.graphs[0].graph.place, device: state.device)
        }
        let support = mac.configuration.url.deletingLastPathComponent().path
        #expect(chmod(support, 0o500) == 0)
        defer { chmod(support, 0o700) }
        try await mac.whileServing {
            try await eventually { try await store.syncState().lastError != nil }
            #expect(mac.log.contains("couldn't be removed from the configuration"), "\(mac.log)")
            #expect(try mac.configuration.load().graphs[0].origin != nil)
            #expect(chmod(support, 0o700) == 0)
            try await eventually {
                DarwinNotification.post(ConfigurationFile.changedNotification)
                return try mac.configuration.load().graphs[0].origin == nil
            }
            let back = try await mac.run(["repair", "g", "--yes"] + mac.remote)
            // The patience for the look can also end the wait for the rest. The service goes on.
            #expect(back.status == 0 || back.text.contains("(stopped-waiting)"), "\(back.text)")
            try await eventually {
                let now = try await store.syncState()
                return now.place == state.place && now.repair == nil && now.lastError == nil
            }
        }
    }
}
