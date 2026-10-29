import Foundation
import GraphStore
import GraphSync
import SQLite3
import Security
@testable import SyncService
import Synchronization
import Testing

func temporaryDirectory() -> URL {
    let url = FileManager.default.temporaryDirectory
        .appending(path: "SyncServiceTests-\(UUID().uuidString)", directoryHint: .isDirectory)
    try! FileManager.default.createDirectory(at: url, withIntermediateDirectories: true)
    return url
}

/// Waits until `condition` holds, checking every 10 ms, for up to 20 s.
func eventually(
    _ what: String, within timeout: Duration = .seconds(20),
    _ condition: () async throws -> Bool
) async throws {
    let deadline = ContinuousClock.now + timeout
    while ContinuousClock.now < deadline {
        if try await condition() { return }
        try await Task.sleep(for: .milliseconds(10))
    }
    #expect(try await condition(), "\(what)")
}

@Suite struct ArgumentTests {
    let remote = RemoteOptions(endpoint: "https://a.r2.example", bucket: "b", prefix: "graphs")
    let remoteWords = [
        "--endpoint", "https://a.r2.example", "--bucket", "b", "--prefix", "graphs",
    ]

    @Test func commands() throws {
        #expect(try Invocation.parse(["run"]) == Invocation(command: .run))
        #expect(try Invocation.parse(["dismiss", "g"])
            == Invocation(command: .dismiss(directory: "g")))
        #expect(try Invocation.parse(["--config", "/c.json", "status", "--no-launchctl"])
            == Invocation(command: .status(directory: nil), configPath: "/c.json",
                          skipLaunchctl: true))
        #expect(try Invocation.parse(["status", "g"]).command == .status(directory: "g"))
        #expect(try Invocation.parse(["add", "~/Graphs/main"] + remoteWords).command
            == .add(directory: "~/Graphs/main", remote: remote))
        #expect(try Invocation.parse(["add", "g"]).command == .add(directory: "g", remote: nil))
        var regional = remote
        regional.region = "eu"
        #expect(try Invocation.parse(["add", "g", "--region=eu"] + remoteWords).command
            == .add(directory: "g", remote: regional))
        #expect(try Invocation.parse(["remove", "g"]).command == .remove(directory: "g"))
        let graph = GraphID.random()
        #expect(try Invocation.parse(["join", "g", graph.hex.uppercased()] + remoteWords)
            .command == .join(directory: "g", graphID: graph, remote: remote, merge: false))
        #expect(try Invocation.parse(["join", "--merge", "g", graph.hex]).command
            == .join(directory: "g", graphID: graph, remote: nil, merge: true))
        #expect(try Invocation.parse(["rebuild", "g"]).command == .rebuild(directory: "g"))
        #expect(try Invocation.parse(["reseed", "g"]).command
            == .reseed(directory: "g", remote: nil))
        #expect(try Invocation.parse(["reseed", "g"] + remoteWords).command
            == .reseed(directory: "g", remote: remote))
        #expect(try Invocation.parse(["set-credentials", "--access-key-id", "AK"]).command
            == .setCredentials(accessKeyID: "AK"))
        #expect(try Invocation.parse(["set-credentials"]).command
            == .setCredentials(accessKeyID: nil))
        #expect(try Invocation.parse(["print-plist", "--bundle-program", "Contents/MacOS/x"])
            .command == .printPlist(bundleProgram: "Contents/MacOS/x"))
        #expect(try Invocation.parse(["--help"]).command == .help)
        #expect(try Invocation.parse(["help"]).command == .help)
    }

    /// The general options for tests may come anywhere, also after the command.
    @Test func generalOptions() throws {
        #expect(try Invocation.parse([
            "add", "g", "--config", "/c.json", "--no-launchctl", "--credentials-file", "/k.json",
        ]) == Invocation(
            command: .add(directory: "g", remote: nil), configPath: "/c.json",
            skipLaunchctl: true, credentialsPath: "/k.json"))
        let context = ServiceContext.system(
            configPath: "/c.json", credentialsPath: "/k.json", environment: [:])
        #expect((context.credentials as? FileCredentialStore)?.url.path == "/k.json")
        #expect(context.agentArguments == ["--credentials-file", "/k.json", "--config", "/c.json"])
        #expect(context.programLinkURL.path == "/program")
        #expect(ServiceContext.system(environment: [:]).credentials is KeychainCredentialStore)
        #expect(ProgramLink.defaultURL.path(percentEncoded: false).hasSuffix(
            "Library/Application Support/graph-syncd/program"))
    }

    @Test func errors() {
        func message(_ arguments: [String], name: String = "graph-syncd") -> String? {
            do {
                _ = try Invocation.parse(arguments, programName: name)
                return nil
            } catch {
                return error.description.components(separatedBy: "\n").first
            }
        }
        #expect(message([]) == "usage: graph-syncd <command> [options]")
        #expect(message([], name: "ge sync") == "usage: ge sync <command> [options]")
        #expect(message(["frobnicate"]) == "Unknown command frobnicate")
        #expect(message(["run", "extra"]) == "run takes no arguments")
        #expect(message(["remove"]) == "remove takes <dir>")
        #expect(message(["status", "a", "b"]) == "status takes [<dir>]")
        #expect(message(["add", "g", "--endpoint", "e", "--bucket", "b"])
            == "add needs --prefix with the other remote options")
        #expect(message(["add", "g", "--region", "r"])
            == "add needs --endpoint with the other remote options")
        #expect(message(["status", "--bucket", "b"]) == "status does not take --bucket")
        #expect(message(["add", "g", "--merge"]) == "add does not take --merge")
        #expect(message(["status", "--config"]) == "--config needs a value")
        #expect(message(["status", "--config", "a", "--config", "b"])
            == "--config is given twice")
        #expect(message(["join", "g", "xyz"])
            == "join needs a graph id of 32 hexadecimal digits, not xyz")
        // install and uninstall are gone: the service comes with the app.
        #expect(message(["install"]) == "Unknown command install")
        #expect(message(["uninstall"]) == "Unknown command uninstall")
    }

    @Test func programNames() {
        #expect(Invocation.programName(argv0: "ge sync") == "ge sync")
        #expect(Invocation.programName(argv0: "/x/graph-syncd.app/Contents/MacOS/graph-syncd")
            == "graph-syncd")
        #expect(Invocation.programName(argv0: nil) == "graph-syncd")
        let help = Invocation.usage("ge sync")
        #expect(help.contains("  reseed <dir>"))
        #expect(!help.contains("run"))
        #expect(!help.contains("print-plist"))
        #expect(!help.contains("--config"))
        #expect(!help.contains("install"))
    }
}

@Suite struct ConfigurationTests {
    @Test func loadSaveAddRemove() throws {
        let url = temporaryDirectory().appending(path: "nested/config.json")
        var configuration = try ServiceConfiguration.load(from: url)
        #expect(configuration.graphs.isEmpty)
        let a = GraphConfiguration(
            directory: "/g/a", endpoint: "https://e", bucket: "b", region: "auto", prefix: "p")
        var b = a
        b.directory = "/g/b"
        configuration.add(a)
        configuration.add(b.with(paused: true))
        var a2 = a
        a2.bucket = "other"
        configuration.add(a2)
        #expect(configuration.graphs == [b.with(paused: true), a2])
        try configuration.save(to: url)
        #expect(try ServiceConfiguration.load(from: url) == configuration)
        let text = try String(contentsOf: url, encoding: .utf8)
        #expect(text.contains("\"directory\" : \"/g/b\""))
        // Only a paused entry says so.
        #expect(text.components(separatedBy: "\"paused\" : true").count == 2)
        #expect(!text.contains("false"))
        let removed = configuration.remove(directory: "/g/b")
        let removedAgain = configuration.remove(directory: "/g/b")
        #expect(removed && !removedAgain)
        #expect(configuration.graphs == [a2])
    }

    @Test func olderFilesAreNotPaused() throws {
        let url = temporaryDirectory().appending(path: "config.json")
        try Data("""
            {"graphs": [{"directory": "/g", "endpoint": "file:///r", "bucket": "b",
              "region": "auto", "prefix": "p"}]}
            """.utf8).write(to: url)
        #expect(try ServiceConfiguration.load(from: url).graphs.map(\.paused) == [false])
    }

    @Test func unreadableConfiguration() throws {
        let url = temporaryDirectory().appending(path: "config.json")
        try Data("{\"graphs\": [{\"directory\": 1}]}".utf8).write(to: url)
        #expect {
            _ = try ServiceConfiguration.load(from: url)
        } throws: { error in
            let text = (error as? ServiceError)?.description ?? ""
            return text.hasPrefix("Can't use the configuration \(url.path): ")
                && text.contains("invalid JSON: graphs.0.directory: ")
                && text.hasSuffix("(NSCocoaErrorDomain 4864)")
        }
    }

    @Test func paths() {
        let base = URL(filePath: "/work/dir", directoryHint: .isDirectory)
        #expect(absolutePath("g", relativeTo: base) == "/work/dir/g")
        #expect(absolutePath("../g/", relativeTo: base) == "/work/g")
        #expect(absolutePath("/abs/./g", relativeTo: base) == "/abs/g")
        #expect(absolutePath("~/g", relativeTo: base)
            == FileManager.default.homeDirectoryForCurrentUser.appending(path: "g").path)
    }

    @Test func objectStores() throws {
        var graph = GraphConfiguration(
            directory: "/g", endpoint: "file:///tmp/remote", bucket: "b", region: "auto",
            prefix: "p")
        #expect(!graph.needsCredentials)
        let files = try graph.objectStore { throw ServiceError.noCredentials }
        #expect((files as? FileSystemObjectStore)?.directory.path == "/tmp/remote/b")
        graph.endpoint = "https://acct.r2.cloudflarestorage.com"
        #expect(graph.needsCredentials)
        #expect(throws: ServiceError.noCredentials) {
            _ = try graph.objectStore { throw ServiceError.noCredentials }
        }
        let s3 = try graph.objectStore { S3Credentials(accessKeyID: "a", secretAccessKey: "s") }
        #expect((s3 as? S3ObjectStore)?.configuration.bucket == "b")
        graph.endpoint = "ftp://x"
        #expect(throws: ServiceError.invalidEndpoint("ftp://x")) {
            _ = try graph.objectStore { throw ServiceError.noCredentials }
        }
    }
}

@Suite struct KeychainErrorTests {
    @Test func readableStatuses() {
        func text(_ status: OSStatus) -> String {
            ServiceError.keychain(operation: "store the credentials", status: status).description
        }
        #expect(errSecMissingEntitlement == -34018)
        #expect(text(errSecMissingEntitlement).hasPrefix(
            "This program isn't signed with the Keychain group that the sync service uses "
                + "(keychain-group-missing, OSStatus -34018): "))
        #expect(text(errSecInteractionNotAllowed) == "The Keychain of this device isn't "
            + "available (keychain-not-available, OSStatus -25308): log in at the Mac's screen "
            + "first")
        #expect(text(errSecNotAvailable).contains("(keychain-not-available, OSStatus -25291)"))
        let other = text(errSecDuplicateItem)
        #expect(other.hasPrefix("Can't store the credentials in the Keychain: "))
        #expect(other.hasSuffix("(keychain-error, OSStatus -25299)"))
        #expect(other.count > "Can't store the credentials in the Keychain:  (keychain-error, OSStatus -25299)".count)
    }

    @Test func fileStore() throws {
        let url = temporaryDirectory().appending(path: "dir/credentials.json")
        let store = FileCredentialStore(url: url)
        #expect(try store.load() == nil)
        #expect(try store.accessKeyID() == nil)
        try store.save(S3Credentials(accessKeyID: "AK", secretAccessKey: "s"))
        #expect(try store.load() == S3Credentials(accessKeyID: "AK", secretAccessKey: "s"))
        #expect(try store.accessKeyID() == "AK")
        let mode = try FileManager.default.attributesOfItem(atPath: url.path)[.posixPermissions]
        #expect(mode as? Int == 0o600)
        try store.delete()
        try store.delete()
        #expect(try store.load() == nil)
    }

    @Test func sharedItem() {
        let store = KeychainCredentialStore.shared
        #expect(store.accessGroup == "YJTZ9H869C.io.github.lehmacdj.graph")
        #expect(store.service == "io.github.lehmacdj.graph-syncd")
    }
}

/// Answers `launchctl print` as loaded or not.
final class FakeLaunchctl: Launchctl {
    let calls = Mutex<[[String]]>([])
    let loaded: Mutex<Bool>

    init(loaded: Bool) { self.loaded = Mutex(loaded) }

    var recorded: [[String]] { calls.withLock { $0 } }

    func run(_ arguments: [String]) -> (status: Int32, output: String) {
        calls.withLock { $0.append(arguments) }
        guard arguments.first == "print" else { return (1, "unexpected") }
        return loaded.withLock { $0 } ? (0, "") : (113, "Could not find service")
    }
}

@Suite struct LaunchAgentTests {
    @Test func plist() throws {
        let plist = try #require(try PropertyListSerialization.propertyList(
            from: LaunchAgent.plist(), format: nil) as? NSDictionary)
        #expect(plist == [
            "Label": "io.github.lehmacdj.graph-syncd",
            "BundleProgram": "Contents/Helpers/graph-syncd.app/Contents/MacOS/graph-syncd",
            "ProgramArguments": ["graph-syncd", "run"],
            "RunAtLoad": true,
            "KeepAlive": ["SuccessfulExit": false],
        ] as NSDictionary)
        let other = try #require(try PropertyListSerialization.propertyList(
            from: LaunchAgent.plist(bundleProgram: "Contents/MacOS/x", arguments: ["--config", "/c"]),
            format: nil) as? NSDictionary)
        #expect(other["ProgramArguments"] as? [String] == ["x", "--config", "/c", "run"])
    }

    @Test func loaded() throws {
        let launchctl = FakeLaunchctl(loaded: true)
        #expect(try LaunchAgent.isLoaded(launchctl: launchctl, userID: 501))
        launchctl.loaded.withLock { $0 = false }
        #expect(try !LaunchAgent.isLoaded(launchctl: launchctl, userID: 501))
        #expect(launchctl.recorded == Array(
            repeating: ["print", "gui/501/io.github.lehmacdj.graph-syncd"], count: 2))
        struct Failing: Launchctl {
            func run(_ arguments: [String]) -> (status: Int32, output: String) { (5, "boom\n") }
        }
        #expect {
            _ = try LaunchAgent.isLoaded(launchctl: Failing(), userID: 501)
        } throws: { error in
            (error as? ServiceError)?.description
                == "launchctl print gui/501/io.github.lehmacdj.graph-syncd failed with exit "
                + "status 5: boom"
        }
    }

    @Test func programLink() throws {
        let root = temporaryDirectory()
        let link = root.appending(path: "support/program")
        #expect(ProgramLink.installation(link: link).hasPrefix("not installed (the Nodal app"))
        let app = root.appending(path: "Nodal.app", directoryHint: .isDirectory)
        let executable = app.appending(path: LaunchAgent.embeddedProgram)
        try ProgramLink.point(link, at: executable)
        #expect(ProgramLink.target(link) == executable.path)
        #expect(ProgramLink.installation(link: link).contains("which is gone "
            + "(sync-service-not-found)"))
        try FileManager.default.createDirectory(
            at: executable.deletingLastPathComponent(), withIntermediateDirectories: true)
        FileManager.default.createFile(
            atPath: executable.path, contents: Data(), attributes: [.posixPermissions: 0o755])
        #expect(ProgramLink.installation(link: link)
            == "installed by the Nodal app at \(app.path(percentEncoded: false).dropLast())")
        // Pointing again replaces the link; removing keeps another app's.
        try ProgramLink.point(link, at: executable)
        try ProgramLink.remove(link, ifInside: root.appending(path: "Other.app"))
        #expect(ProgramLink.target(link) != nil)
        try ProgramLink.remove(link, ifInside: app)
        #expect(ProgramLink.target(link) == nil)
    }
}

/// A context in a temporary directory, collecting output. Remotes are
/// in-memory stores (one per endpoint and bucket), and it posts and
/// observes a configuration-changed notification of its own.
final class TestContext: Sendable {
    let root = temporaryDirectory()
    let out = Mutex<[String]>([])
    let err = Mutex<[String]>([])
    let credentials = InMemoryCredentialStore()
    let launchctl = FakeLaunchctl(loaded: true)
    let notification = "io.github.lehmacdj.graph-syncd.test.\(UUID().uuidString)"
    let remotes = Mutex<[String: InMemoryObjectStore]>([:])
    /// The access key ids the remotes were made with.
    let usedCredentials = Mutex<[String]>([])

    var configURL: URL { root.appending(path: "config.json") }

    func remote(_ endpoint: String = TestContext.endpoint, bucket: String = "b")
        -> InMemoryObjectStore
    {
        remotes.withLock { remotes in
            let key = "\(endpoint) \(bucket)"
            if let store = remotes[key] { return store }
            let store = InMemoryObjectStore()
            remotes[key] = store
            return store
        }
    }

    static let endpoint = "file:///test-remote"

    func context(
        secret: String = "", interactive: Bool = false, accessKeyID: String = ""
    ) -> ServiceContext {
        var policy = SyncPolicy()
        policy.idleBeforeCut = .milliseconds(20)
        policy.activeDiscoveryInterval = .milliseconds(100)
        policy.idleDiscoveryInterval = .milliseconds(100)
        policy.retryBase = .milliseconds(20)
        policy.retryMax = .milliseconds(100)
        return ServiceContext(
            programName: "ge sync", configURL: configURL, credentials: credentials,
            launchctl: launchctl, userID: 501, workingDirectory: root, policy: policy,
            output: { line in self.out.withLock { $0.append(line) } },
            errorOutput: { line in self.err.withLock { $0.append(line) } },
            interactive: interactive,
            readLine: { prompt in
                self.out.withLock { $0.append(prompt) }
                return accessKeyID
            },
            readSecret: { _ in secret },
            configurationChangedNotification: notification,
            makeRemote: { graph, credentials in
                if graph.needsCredentials {
                    let used = try credentials()
                    self.usedCredentials.withLock { $0.append(used.accessKeyID) }
                }
                return self.remote(graph.endpoint, bucket: graph.bucket)
            },
            lockTimeout: .seconds(10), handOverTime: .milliseconds(300))
    }

    func run(
        _ arguments: [String], secret: String = "", interactive: Bool = false,
        accessKeyID: String = ""
    ) async throws -> Int32 {
        await GraphSyncd.execute(
            try Invocation.parse(arguments, programName: "ge sync"),
            context: context(secret: secret, interactive: interactive, accessKeyID: accessKeyID))
    }

    var output: String { out.withLock { $0.joined(separator: "\n") } }
    var errors: String { err.withLock { $0.joined(separator: "\n") } }

    func clearOutput() {
        out.withLock { $0 = [] }
        err.withLock { $0 = [] }
    }

    func configuration() throws -> ServiceConfiguration {
        try ServiceConfiguration.load(from: configURL)
    }

    /// A running service, stopped by the returned function.
    func startService() -> @Sendable () async throws -> Int32 {
        let (stops, stop) = AsyncStream.makeStream(of: String.self)
        let context = context()
        let run = Task { try await ServiceRunner(context: context).run(until: stops) }
        return {
            stop.yield("Test done")
            return try await run.value
        }
    }
}

let remoteWords = [
    "--endpoint", TestContext.endpoint, "--bucket", "b", "--prefix", "graphs",
]

@Suite struct CommandTests {
    @Test func addingAndRemovingGraphs() async throws {
        let t = TestContext()
        let local = try await GraphStore.create(at: t.root.appending(path: "local"))
        try await local.addNode("n00000000000")
        let changes = DarwinNotification.observe(t.notification)
        #expect(try await t.run(["add", "local"] + remoteWords) == 0)
        #expect(try await local.mode() == .synced)
        #expect(t.output.contains("Switched \(t.root.path)/local from local to synced"))
        #expect(t.output.contains("Syncing \(t.root.path)/local (graph \(local.graphID.hex)) "
            + "with file:///test-remote bucket b prefix graphs"))
        #expect(t.output.contains("On another device: ge sync join <dir> \(local.graphID.hex) "
            + "--endpoint file:///test-remote --bucket b --prefix graphs"))
        // Each change tells the service.
        var iterator = changes.makeAsyncIterator()
        _ = await iterator.next()
        let configuration = try t.configuration()
        #expect(configuration.graphs.map(\.directory) == ["\(t.root.path)/local"])
        #expect(configuration.graphs[0].endpoint == TestContext.endpoint)

        #expect(try await t.run(["add", "missing"] + remoteWords) == 1)
        #expect(t.errors.contains("ge sync: There is nothing at \(t.root.path)/missing "
            + "(no-graph-directory)"))
        try FileManager.default.createDirectory(
            at: t.root.appending(path: "nodefiles"), withIntermediateDirectories: true)
        #expect(try await t.run(["add", "nodefiles"] + remoteWords) == 1)
        #expect(t.errors.contains("(not-a-sqlite-graph); for a graph of node files, ge "
            + "--import-node-files"))
        #expect(try await t.run(
            ["add", "local", "--endpoint", "ftp://x", "--bucket", "b", "--prefix", "p"]) == 1)
        #expect(t.errors.contains("(invalid-endpoint)"))

        #expect(try await t.run(["remove", "local"]) == 0)
        #expect(try t.configuration().graphs.isEmpty)
        #expect(try await t.run(["remove", "local"]) == 1)
        #expect(t.errors.contains("The sync service doesn't sync \(t.root.path)/local "
            + "(graph-not-configured)"))
    }

    /// Switching a graph to synced writes nothing of the engine's (the
    /// fixture generator relies on an empty `sync_state`).
    @Test func addLeavesTheEngineStateEmpty() async throws {
        let t = TestContext()
        let store = try await GraphStore.create(at: t.root.appending(path: "g"))
        try await store.addNode("a00000000000")
        #expect(try await t.run(["add", "g"] + remoteWords) == 0)
        var db: OpaquePointer?
        #expect(sqlite3_open(store.directory.appending(path: "graph.sqlite3").path, &db) == SQLITE_OK)
        defer { sqlite3_close(db) }
        var statement: OpaquePointer?
        #expect(sqlite3_prepare_v2(db, "SELECT count(*) FROM sync_state", -1, &statement, nil)
            == SQLITE_OK)
        defer { sqlite3_finalize(statement) }
        #expect(sqlite3_step(statement) == SQLITE_ROW)
        #expect(sqlite3_column_int(statement, 0) == 0)
    }

    /// `add` without remote options resumes a configured (paused) graph.
    @Test func addResumesAPausedGraph() async throws {
        let t = TestContext()
        _ = try await GraphStore.create(at: t.root.appending(path: "g"))
        #expect(try await t.run(["add", "g"]) == 1)
        #expect(t.errors.contains("this needs --endpoint, --bucket and --prefix (needs-remote)"))
        #expect(try await t.run(["add", "g"] + remoteWords) == 0)
        var configuration = try t.configuration()
        configuration.add(configuration.graphs[0].with(paused: true))
        try configuration.save(to: t.configURL)
        #expect(try await t.run(["add", "g"]) == 0)
        #expect(try t.configuration().graphs.map(\.paused) == [false])
        #expect(try t.configuration().graphs[0].bucket == "b")
    }

    /// The configuration is saved before the graph is switched to synced,
    /// so a failed save leaves the graph as it was.
    @Test func addingSavesTheConfigurationFirst() async throws {
        let t = TestContext()
        let local = try await GraphStore.create(at: t.root.appending(path: "local"))
        #expect(chmod(t.root.path, 0o555) == 0)
        defer { chmod(t.root.path, 0o755) }
        #expect(try await t.run(["add", "local"] + remoteWords) == 1)
        #expect(try await local.mode() == .local)
    }

    @Test func credentials() async throws {
        let t = TestContext()
        #expect(try await t.run(["set-credentials", "--access-key-id", "AK"], secret: "\n") == 1)
        #expect(t.errors.contains("No secret access key was given (empty-secret)"))
        #expect(try await t.run(["set-credentials"], secret: "s") == 1)
        #expect(t.errors.contains("set-credentials needs --access-key-id <id> when standard "
            + "input isn't a terminal"))
        // Storing them tells the service.
        let changes = DarwinNotification.observe(t.notification)
        #expect(try await t.run(
            ["set-credentials", "--access-key-id", "AK"], secret: "s3cret\n") == 0)
        var iterator = changes.makeAsyncIterator()
        _ = await iterator.next()
        #expect(t.credentials.load() == S3Credentials(accessKeyID: "AK", secretAccessKey: "s3cret"))
        #expect(t.output.contains("Stored the credentials for AK in the Keychain"))
        // On a terminal, the id is asked for.
        #expect(try await t.run(
            ["set-credentials"], secret: "other", interactive: true, accessKeyID: "AK2") == 0)
        #expect(t.output.contains("Access key id: "))
        #expect(t.credentials.load() == S3Credentials(accessKeyID: "AK2", secretAccessKey: "other"))
    }

    @Test func addingAsksForMissingCredentials() async throws {
        let https = ["--endpoint", "https://e.example", "--bucket", "b", "--prefix", "p"]
        let t = TestContext()
        _ = try await GraphStore.create(at: t.root.appending(path: "g"))
        #expect(try await t.run(["add", "g"] + https) == 0)
        #expect(t.errors.contains("warning: No object storage credentials are stored on this "
            + "Mac (no-credentials); ge sync set-credentials stores them"))
        let t2 = TestContext()
        _ = try await GraphStore.create(at: t2.root.appending(path: "g"))
        #expect(try await t2.run(
            ["add", "g"] + https, secret: "s", interactive: true, accessKeyID: "AK") == 0)
        #expect(t2.output.contains("No object storage credentials are stored on this Mac yet."))
        #expect(t2.credentials.accessKeyID() == "AK")
        // Stored credentials aren't asked for again.
        t2.clearOutput()
        #expect(try await t2.run(["add", "g"], interactive: true) == 0)
        #expect(!t2.output.contains("Access key id"))
    }

    @Test func status() async throws {
        let t = TestContext()
        #expect(try await t.run(["status"]) == 0)
        #expect(t.output.contains("Sync service: not installed (the Nodal app installs it"))
        #expect(t.output.contains("; loaded"))
        #expect(t.output.contains("Credentials: none (ge sync set-credentials stores them)"))
        #expect(t.output.contains("No graphs are configured; ge sync add <dir> syncs one"))
        t.credentials.save(S3Credentials(accessKeyID: "AKID", secretAccessKey: "s"))
        let store = try await GraphStore.create(at: t.root.appending(path: "g"))
        #expect(try await t.run(["add", "g"] + remoteWords) == 0)
        try await store.addNode("a00000000000")
        try await store.addNode("b00000000000")
        try await store.setSyncText("last_error", "Could not reach object storage (code 7)")
        try await store.setSyncInteger("clock_offset_ms", -45_000)
        try await store.setSyncInteger("invalid_ops", 2)
        var configuration = try t.configuration()
        configuration.add(GraphConfiguration(
            directory: t.root.appending(path: "gone").path, endpoint: "file:///r", bucket: "b",
            region: "auto", prefix: "p", paused: true))
        try configuration.save(to: t.configURL)
        t.clearOutput()
        #expect(try await t.run(["status"]) == 1)
        let output = t.output
        #expect(output.contains("Credentials: stored for AKID"))
        #expect(output.contains("  graph id: \(store.graphID.hex)"))
        #expect(output.contains("  engine: not running"))
        let pending = try await store.lastOwnSeq() - store.uploadedSeq()
        #expect(pending >= 2)
        #expect(output.contains("  pending own operations: \(pending)"))
        #expect(output.contains("  deferred operations: 0"))
        #expect(output.contains("  invalid operations (applied as empty): 2"))
        #expect(output.contains("  clock offset from object storage: -45 s (warning: more than "
            + "half the allowed drift of 60 s"))
        #expect(output.contains("  last error: Could not reach object storage (code 7)"))
        #expect(output.contains("gone is not a SQLite graph"))
        #expect(output.contains("  paused by a recovery that didn't finish; ge sync add "
            + "\(t.root.path)/gone resumes it"))
        #expect(!output.contains("maintenance:"))
        #expect(!output.contains("notice:"))

        // With a directory: that graph only, configured or not.
        let other = try await GraphStore.create(at: t.root.appending(path: "other"))
        t.clearOutput()
        #expect(try await t.run(["status", "other"]) == 0)
        #expect(t.output.contains("  not synced by the sync service (ge sync add <dir> syncs it)"))
        #expect(t.output.contains("  graph id: \(other.graphID.hex)"))
        #expect(!t.output.contains(store.graphID.hex))

        // Notices stay until dismissed.
        try await store.addNotice(.dataLost, "The data 00ff was lost")
        _ = try await t.run(["status"])
        #expect(t.output.contains("  notice: data lost before upload: The data 00ff was lost"))
        #expect(t.output.contains("(ge sync dismiss <dir> dismisses the notices)"))
        #expect(try await t.run(["dismiss", "g"]) == 0)
        #expect(try await store.notices().isEmpty)

        // Status never writes: it works while another process holds the write
        // lock, and during maintenance, which it reports.
        var db: OpaquePointer?
        #expect(sqlite3_open(store.directory.appending(path: "graph.sqlite3").path, &db) == SQLITE_OK)
        #expect(sqlite3_exec(
            db, "UPDATE meta SET value = 'migrating' WHERE key = 'maintenance'", nil, nil, nil)
            == SQLITE_OK)
        #expect(sqlite3_exec(db, "BEGIN IMMEDIATE", nil, nil, nil) == SQLITE_OK)
        defer { sqlite3_close(db) }
        let before = ContinuousClock.now
        #expect(try await t.run(["status"]) == 1)
        #expect(ContinuousClock.now - before < .seconds(4))
        #expect(t.output.contains("  maintenance: migrating"))
        sqlite3_exec(db, "ROLLBACK", nil, nil, nil)
    }

    @Test func printPlist() async throws {
        let t = TestContext()
        #expect(try await t.run(["print-plist"]) == 0)
        #expect(t.output.contains(
            "<string>Contents/Helpers/graph-syncd.app/Contents/MacOS/graph-syncd</string>"))
    }

    @Test func joiningANewDirectory() async throws {
        let t = TestContext()
        let graph = GraphID.random()
        // Nothing at the remote: a mistyped id changes nothing.
        #expect(try await t.run(["join", "new", graph.hex] + remoteWords) == 1)
        #expect(t.errors.contains("Graph \(graph.hex) has nothing at file:///test-remote "
            + "bucket b prefix graphs (graph-not-found)"))
        #expect(!FileManager.default.fileExists(atPath: t.root.appending(path: "new").path))
        #expect(try t.configuration().graphs.isEmpty)
        #expect(try await t.run(["join", "new", graph.hex]) == 1)
        #expect(t.errors.contains("(needs-remote)"))

        // A graph that has segments there.
        let source = try await GraphStore.create(
            at: t.root.appending(path: "source"), mode: .synced, graphID: graph)
        try await source.addNode("a00000000000")
        let engine = try #require(try await SyncEngine.startIfLockAvailable(
            store: source, remote: t.remote(), prefix: "graphs"))
        try await engine.flush()
        await engine.stop()
        #expect(try await t.run(["join", "new", graph.hex] + remoteWords) == 0)
        let store = try await GraphStore.open(at: t.root.appending(path: "new"))
        #expect(store.graphID == graph)
        #expect(try await store.mode() == .synced)
        #expect(try t.configuration().graphs.map(\.directory) == ["\(t.root.path)/new"])

        // A directory holding a graph needs --merge.
        #expect(try await t.run(["join", "source", GraphID.random().hex] + remoteWords) == 1)
        #expect(t.errors.contains("joining merges it into graph"))
        #expect(t.errors.contains("give --merge to do that (merge-needed)"))
    }
}

@Suite(.serialized) struct RunnerTests {
    /// Adding a graph with `add`, and its engine running.
    func added(_ t: TestContext, _ name: String, mode: GraphStore.Mode = .synced) async throws
        -> GraphStore
    {
        let store = try await GraphStore.create(at: t.root.appending(path: name), mode: mode)
        #expect(try await t.run(["add", name] + remoteWords) == 0)
        return store
    }

    @Test func reloadsOnTheNotification() async throws {
        let t = TestContext()
        let a = try await added(t, "a")
        let stop = t.startService()
        try await eventually("a's engine runs") { try EngineLock.isHeld(graph: a.directory) }
        let b = try await GraphStore.create(at: t.root.appending(path: "b"), mode: .synced)
        var configuration = try t.configuration()
        _ = configuration.remove(directory: a.directory.path(percentEncoded: false)
            .trimmingSuffix("/"))
        configuration.add(remoteWordsConfiguration(b.directory))
        try configuration.save(to: t.configURL)
        DarwinNotification.post(t.notification)
        try await eventually("a stops and b starts") {
            try !EngineLock.isHeld(graph: a.directory) && EngineLock.isHeld(graph: b.directory)
        }
        // Pausing stops it too; unpausing starts it again.
        configuration.add(remoteWordsConfiguration(b.directory).with(paused: true))
        try configuration.save(to: t.configURL)
        DarwinNotification.post(t.notification)
        try await eventually("b stops") { try !EngineLock.isHeld(graph: b.directory) }
        #expect(try await t.run(["add", "b"]) == 0)
        try await eventually("b starts") { try EngineLock.isHeld(graph: b.directory) }
        #expect(try await stop() == 0)
        #expect(try !EngineLock.isHeld(graph: b.directory))
    }

    @Test func credentialsChangeRestartsEnginesThatNeedThem() async throws {
        let t = TestContext()
        t.credentials.save(S3Credentials(accessKeyID: "first", secretAccessKey: "s"))
        let store = try await GraphStore.create(at: t.root.appending(path: "g"), mode: .synced)
        let local = try await added(t, "local")
        #expect(try await t.run(
            ["add", "g", "--endpoint", "https://e.example", "--bucket", "b", "--prefix", "p"])
            == 0)
        let stop = t.startService()
        try await eventually("both engines run") {
            try EngineLock.isHeld(graph: store.directory) && EngineLock.isHeld(graph: local.directory)
        }
        #expect(t.usedCredentials.withLock { $0 } == ["first"])
        t.clearOutput()
        #expect(try await t.run(["set-credentials", "--access-key-id", "second"], secret: "x") == 0)
        try await eventually("the engine restarts with the new credentials") {
            let held = try EngineLock.isHeld(graph: store.directory)
            return t.usedCredentials.withLock { $0 } == ["first", "second"] && held
        }
        // The file: graph needs none and keeps running.
        #expect(!t.errors.contains("Stopped syncing \(local.directory.path(percentEncoded: false))"))
        #expect(try await stop() == 0)
    }

    @Test func staysUpWithNothingConfigured() async throws {
        let t = TestContext()
        let stop = t.startService()
        try await eventually("it waits") { t.errors.contains("No graphs are configured") }
        let store = try await added(t, "g")
        try await eventually("the added graph starts") {
            try EngineLock.isHeld(graph: store.directory)
        }
        #expect(try await stop() == 0)
        #expect(t.errors.contains("Test done; stopping"))
    }

    /// A graph that can't start (its volume is not mounted yet, say) is
    /// tried again with backoff.
    @Test func graphsThatCantStartAreRetried() async throws {
        let t = TestContext()
        let directory = t.root.appending(path: "later")
        var configuration = ServiceConfiguration()
        configuration.add(remoteWordsConfiguration(directory))
        try configuration.save(to: t.configURL)
        let stop = t.startService()
        try await eventually("two failed starts") {
            t.errors.components(separatedBy: "Can't sync \(directory.path)").count > 2
        }
        _ = try await GraphStore.create(at: directory, mode: .synced)
        try await eventually("the engine starts") { t.errors.contains("Syncing \(directory.path)") }
        #expect(try await stop() == 0)
    }
}

/// The configuration entry of `directory` on the test remote.
func remoteWordsConfiguration(_ directory: URL) -> GraphConfiguration {
    GraphConfiguration(
        directory: directory.path(percentEncoded: false).trimmingSuffix("/"),
        endpoint: TestContext.endpoint, bucket: "b", region: "auto", prefix: "graphs")
}

extension String {
    func trimmingSuffix(_ suffix: String) -> String {
        hasSuffix(suffix) && count > suffix.count ? String(dropLast(suffix.count)) : self
    }
}

@Suite(.serialized) struct RecoveryTests {
    /// A synced graph, configured and uploaded by a running service.
    func syncing(_ t: TestContext, _ name: String = "g", edges: [GraphEdge]) async throws
        -> GraphStore
    {
        let store = try await GraphStore.create(at: t.root.appending(path: name))
        for edge in edges { try await store.insertEdge(edge) }
        #expect(try await t.run(["add", name] + remoteWords) == 0)
        return store
    }

    func uploaded(_ store: GraphStore) async throws -> Bool {
        let s = try await GraphStore.open(at: store.directory, readOnly: true)
        return try await s.uploadedSeq() == s.lastOwnSeq()
    }

    let ab = GraphEdge(source: "a00000000000", label: "to", sink: "b00000000000")
    let bc = GraphEdge(source: "b00000000000", label: "to", sink: "c00000000000")

    @Test func rebuildWhileTheServiceSyncs() async throws {
        let t = TestContext()
        let store = try await syncing(t, edges: [ab, bc])
        let stop = t.startService()
        try await eventually("uploaded") { try await uploaded(store) }
        let before = try await store.edges()
        t.clearOutput()
        #expect(try await t.run(["rebuild", "g"]) == 0, "\(t.errors)")
        #expect(t.output.contains("Rebuilding \(store.directory.path(percentEncoded: false))"))
        #expect(t.output.contains("Rebuilt \(t.root.path)/g"))
        let after = try await GraphStore.open(at: store.directory, readOnly: true)
        #expect(try await after.maintenance() == nil)
        #expect(try await after.edges() == before)
        #expect(try t.configuration().graphs.map(\.paused) == [false])
        try await eventually("the service syncs it again") {
            try EngineLock.isHeld(graph: store.directory)
        }
        #expect(try await stop() == 0)
    }

    /// Without a running service the local step is made and the rebuild
    /// finishes when the service runs, keeping the own operations that
    /// weren't uploaded.
    @Test func rebuildKeepsOwnOperations() async throws {
        let t = TestContext()
        let store = try await syncing(t, edges: [ab])
        var stop = t.startService()
        try await eventually("uploaded") { try await uploaded(store) }
        #expect(try await stop() == 0)
        try await store.insertEdge(bc)
        #expect(try await t.run(["rebuild", "g"]) == 0, "\(t.errors)")
        #expect(t.output.contains("The sync service isn't running, so the rebuild finishes when "
            + "it runs (sync-service-not-running)"))
        let reading = try await GraphStore.open(at: store.directory, readOnly: true)
        #expect(try await reading.maintenance() == .rebuilding)
        stop = t.startService()
        try await eventually("rebuilt and uploaded") {
            let s = try await GraphStore.open(at: store.directory, readOnly: true)
            let clear = try await s.maintenance() == nil
            let uploaded = try await s.uploadedSeq()
            let last = try await s.lastOwnSeq()
            return clear && uploaded == last
        }
        #expect(try await reading.edges() == [ab, bc])
        #expect(try await stop() == 0)
    }

    @Test func reseedShowsTheIdOnlyOnceUploaded() async throws {
        let t = TestContext()
        let store = try await syncing(t, edges: [ab, bc])
        let old = store.graphID
        let stop = t.startService()
        try await eventually("uploaded") { try await uploaded(store) }
        t.clearOutput()
        #expect(try await t.run(["reseed", "g"] + [
            "--endpoint", TestContext.endpoint, "--bucket", "new", "--prefix", "graphs",
        ]) == 0, "\(t.errors)")
        let reopened = try await GraphStore.open(at: store.directory, readOnly: true)
        let new = reopened.graphID
        #expect(new != old)
        let line = "Re-seeded \(t.root.path)/g as graph \(new.hex)"
        #expect(t.output.contains(line))
        #expect(t.output.contains("On each other device: ge sync join --merge <dir> \(new.hex) "
            + "--endpoint file:///test-remote --bucket new --prefix graphs"))
        // When it printed the id, every seed operation was in the new bucket.
        let keys = await t.remote(bucket: "new").keys
        let last = try await reopened.lastOwnSeq()
        let ends = keys.filter { $0.hasPrefix("graphs/\(new.hex)/ops/v1/") }
            .compactMap { UInt64($0.split(separator: "/").last!.prefix(20)) }
        #expect(ends.max() == last)
        #expect(try t.configuration().graphs.map(\.bucket) == ["new"])
        #expect(try t.configuration().graphs.map(\.paused) == [false])
        #expect(try await stop() == 0)
    }

    @Test func joinMergesALocalGraphAndReportsConflicts() async throws {
        let t = TestContext()
        let source = try await syncing(t, "source", edges: [ab])
        _ = try await source.setData(Data("theirs".utf8), for: "n00000000000")
        let local = try await GraphStore.create(at: t.root.appending(path: "local"))
        try await local.insertEdge(bc)
        _ = try await local.setData(Data("mine".utf8), for: "n00000000000")
        let stop = t.startService()
        try await eventually("uploaded") { try await uploaded(source) }
        #expect(try await t.run(["join", "local", source.graphID.hex] + remoteWords) == 1)
        #expect(t.errors.contains("(merge-needed)"))
        t.clearOutput()
        #expect(try await t.run(
            ["join", "--merge", "local", source.graphID.hex] + remoteWords) == 0, "\(t.errors)")
        #expect(t.output.contains("Joined \(t.root.path)/local to graph \(source.graphID.hex)"))
        #expect(t.output.contains("notice: join conflict: "))
        let joined = try await GraphStore.open(at: local.directory, readOnly: true)
        #expect(joined.graphID == source.graphID)
        #expect(try await joined.mode() == .synced)
        #expect(try await joined.edges() == [ab, bc])
        // The fact only the joining device had reaches the other.
        try await eventually("bc reaches the source") { try await source.edges().contains(bc) }
        #expect(try await stop() == 0)
    }

    @Test func refusedDuringMaintenance() async throws {
        let t = TestContext()
        let store = try await syncing(t, edges: [ab])
        var db: OpaquePointer?
        #expect(sqlite3_open(store.directory.appending(path: "graph.sqlite3").path, &db) == SQLITE_OK)
        #expect(sqlite3_exec(
            db, "UPDATE meta SET value = 'new-identity' WHERE key = 'maintenance'", nil, nil, nil)
            == SQLITE_OK)
        sqlite3_close(db)
        let before = try t.configuration()
        #expect(try await t.run(["rebuild", "g"]) == 1)
        #expect(t.errors.contains("(graph-in-maintenance: new-identity)"))
        #expect(try await t.run(["reseed", "g"]) == 1)
        #expect(try t.configuration() == before)
        let reading = try await GraphStore.open(at: store.directory, readOnly: true)
        #expect(try await reading.edges() == [ab])
        #expect(try await reading.maintenance() == .newIdentity)
    }

    /// A recovery that dies after letting go of the graph leaves its entry
    /// paused, and `add` resumes it.
    @Test func interruptedRecoveryLeavesTheEntryPaused() async throws {
        let t = TestContext()
        let store = try await syncing(t, edges: [ab])
        let entry = try #require(try t.configuration().graphs.first)
        try await ServiceHost(context: t.context()).letGo(store.directory, remote: entry)
        #expect(try t.configuration().graphs.map(\.paused) == [true])
        let stop = t.startService()
        _ = try await t.run(["status"])
        #expect(t.output.contains("paused by a recovery that didn't finish"))
        try await Task.sleep(for: .milliseconds(200))
        #expect(try !EngineLock.isHeld(graph: store.directory))
        #expect(try await t.run(["add", "g"]) == 0)
        try await eventually("it syncs again") { try EngineLock.isHeld(graph: store.directory) }
        #expect(try await stop() == 0)
    }

    @Test func busyServiceTimesOutAndResumes() async throws {
        let t = TestContext()
        let store = try await syncing(t, edges: [ab])
        let lock = try #require(try await EngineLock.tryAcquire(graph: store.directory))
        var context = t.context()
        context.lockTimeout = .milliseconds(300)
        let code = await GraphSyncd.execute(
            try Invocation.parse(["rebuild", "g"], programName: "ge sync"), context: context)
        #expect(code == 1)
        #expect(t.output.contains("Waiting for the sync service to stop syncing"))
        #expect(t.errors.contains("didn't stop syncing \(t.root.path)/g within 0.3 s "
            + "(sync-service-busy)"))
        #expect(try t.configuration().graphs.map(\.paused) == [false])
        let reading = try await GraphStore.open(at: store.directory, readOnly: true)
        #expect(try await reading.maintenance() == nil)
        withExtendedLifetime(lock) {}
    }
}
