import Foundation
import GraphStore
import SQLite3
import GraphSync
@testable import SyncService
import Synchronization
import Testing

func temporaryDirectory() -> URL {
    let url = FileManager.default.temporaryDirectory
        .appending(path: "SyncServiceTests-\(UUID().uuidString)", directoryHint: .isDirectory)
    try! FileManager.default.createDirectory(at: url, withIntermediateDirectories: true)
    return url
}

@Suite struct ArgumentTests {
    @Test func commands() throws {
        #expect(try Invocation.parse(["run"]) == Invocation(command: .run))
        #expect(try Invocation.parse(["dismiss", "g"])
            == Invocation(command: .dismiss(directory: "g")))
        #expect(try Invocation.parse(["--config", "/c.json", "status", "--no-launchctl"])
            == Invocation(command: .status, configPath: "/c.json", skipLaunchctl: true))
        #expect(try Invocation.parse(["install", "--launch-agents-dir=/tmp/la"])
            == Invocation(command: .install, launchAgentsDirectory: "/tmp/la"))
        let graph = GraphID.random()
        #expect(try Invocation.parse([
            "add-graph", "~/Graphs/main", "--endpoint", "https://a.r2.example", "--bucket", "b",
            "--prefix", "graphs", "--join", graph.hex,
        ]).command == .addGraph(
            directory: "~/Graphs/main", endpoint: "https://a.r2.example", bucket: "b",
            region: "auto", prefix: "graphs", join: graph))
        #expect(try Invocation.parse([
            "add-graph", "g", "--endpoint", "e", "--bucket", "b", "--prefix", "", "--region", "r",
        ]).command == .addGraph(
            directory: "g", endpoint: "e", bucket: "b", region: "r", prefix: "", join: nil))
        #expect(try Invocation.parse(["remove-graph", "g"]).command == .removeGraph(directory: "g"))
        #expect(try Invocation.parse(["set-credentials", "--access-key-id", "AK"]).command
            == .setCredentials(accessKeyID: "AK"))
        #expect(try Invocation.parse(["print-plist", "--bundle-program", "Contents/MacOS/x"])
            .command == .printPlist(bundleProgram: "Contents/MacOS/x"))
        #expect(try Invocation.parse(["--help"]).command == .help)
        #expect(try Invocation.parse(["uninstall"]).command == .uninstall)
    }

    @Test func errors() {
        func message(_ arguments: [String]) -> String? {
            do {
                _ = try Invocation.parse(arguments)
                return nil
            } catch {
                return error.description.components(separatedBy: "\n").first
            }
        }
        #expect(message([]) == "usage: graph-syncd [--config <file>] <command> [options]")
        #expect(message(["frobnicate"]) == "Unknown command frobnicate")
        #expect(message(["run", "extra"]) == "run takes no arguments")
        #expect(message(["remove-graph"]) == "remove-graph takes <dir>")
        #expect(message(["add-graph", "g", "--endpoint", "e", "--bucket", "b"])
            == "add-graph needs --prefix")
        #expect(message(["status", "--bucket", "b"]) == "status does not take --bucket")
        #expect(message(["status", "--config"]) == "--config needs a value")
        #expect(message(["status", "--config", "a", "--config", "b"])
            == "--config is given twice")
        #expect(message([
            "add-graph", "g", "--endpoint", "e", "--bucket", "b", "--prefix", "p", "--join", "xyz",
        ]) == "--join needs a graph id of 32 hexadecimal digits, not xyz")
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
        configuration.add(b)
        var a2 = a
        a2.bucket = "other"
        configuration.add(a2)
        #expect(configuration.graphs == [b, a2])
        try configuration.save(to: url)
        #expect(try ServiceConfiguration.load(from: url) == configuration)
        let text = try String(contentsOf: url, encoding: .utf8)
        #expect(text.contains("\"directory\" : \"/g/b\""))
        let removed = configuration.remove(directory: "/g/b")
        let removedAgain = configuration.remove(directory: "/g/b")
        #expect(removed && !removedAgain)
        #expect(configuration.graphs == [a2])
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

/// Records launchctl invocations and answers `print` as loaded or not.
final class RecordingLaunchctl: Launchctl {
    let calls = Mutex<[[String]]>([])
    let loaded: Mutex<Bool>

    init(loaded: Bool) { self.loaded = Mutex(loaded) }

    var recorded: [[String]] { calls.withLock { $0 } }

    func run(_ arguments: [String]) -> (status: Int32, output: String) {
        calls.withLock { $0.append(arguments) }
        switch arguments.first {
        case "print": return loaded.withLock { $0 } ? (0, "") : (113, "Could not find service")
        case "bootout": loaded.withLock { $0 = false }
        case "bootstrap": loaded.withLock { $0 = true }
        default: break
        }
        return (0, "")
    }
}

@Suite struct LaunchAgentTests {
    @Test func plist() throws {
        let data = try LaunchAgent.plist(
            program: .path("/usr/local/bin/graph-syncd"), arguments: ["--config", "/c.json"])
        let plist = try #require(
            try PropertyListSerialization.propertyList(from: data, format: nil) as? NSDictionary)
        #expect(plist == [
            "Label": "io.github.lehmacdj.graph-syncd",
            "ProgramArguments": ["/usr/local/bin/graph-syncd", "--config", "/c.json", "run"],
            "RunAtLoad": true,
            "KeepAlive": ["SuccessfulExit": false],
        ] as NSDictionary)
        let embedded = try #require(try PropertyListSerialization.propertyList(
            from: LaunchAgent.plist(program: .bundleProgram("Contents/MacOS/graph-syncd")),
            format: nil) as? NSDictionary)
        #expect(embedded["BundleProgram"] as? String == "Contents/MacOS/graph-syncd")
        #expect(embedded["ProgramArguments"] as? [String] == ["graph-syncd", "run"])
    }

    @Test func installAndUninstall() throws {
        let directory = temporaryDirectory().appending(path: "LaunchAgents")
        let launchctl = RecordingLaunchctl(loaded: false)
        let installer = LaunchAgentInstaller(
            agentsDirectory: directory, launchctl: launchctl, userID: 501)
        try installer.install(executable: URL(filePath: "/bin/graph-syncd"))
        let plistPath = directory.appending(path: "io.github.lehmacdj.graph-syncd.plist").path
        #expect(FileManager.default.fileExists(atPath: plistPath))
        // Installing again replaces the loaded agent.
        try installer.install(executable: URL(filePath: "/bin/graph-syncd"))
        #expect(try installer.restartIfLoaded())
        #expect(try installer.uninstall())
        #expect(!FileManager.default.fileExists(atPath: plistPath))
        #expect(try !installer.uninstall())
        #expect(try !installer.restartIfLoaded())
        let service = "gui/501/io.github.lehmacdj.graph-syncd"
        #expect(launchctl.recorded == [
            ["print", service], ["bootstrap", "gui/501", plistPath],
            ["print", service], ["bootout", service], ["bootstrap", "gui/501", plistPath],
            ["print", service], ["kickstart", "-k", service],
            ["print", service], ["bootout", service],
            ["print", service],
            ["print", service],
        ])
    }

    @Test func failuresKeepTheExitStatus() {
        struct Failing: Launchctl {
            func run(_ arguments: [String]) -> (status: Int32, output: String) {
                arguments.first == "print" ? (113, "") : (5, "Bootstrap failed: 5: Input/output error\n")
            }
        }
        let installer = LaunchAgentInstaller(
            agentsDirectory: temporaryDirectory(), launchctl: Failing(), userID: 501)
        #expect {
            try installer.install(executable: URL(filePath: "/bin/graph-syncd"))
        } throws: { error in
            (error as? ServiceError)?.description == "launchctl bootstrap gui/501 "
                + "\(installer.plistURL.path) failed with exit status 5: Bootstrap failed: 5: "
                + "Input/output error"
        }
    }
}

/// A context in a temporary directory, collecting output.
final class TestContext: Sendable {
    let root = temporaryDirectory()
    let out = Mutex<[String]>([])
    let err = Mutex<[String]>([])
    let credentials = InMemoryCredentialStore()
    let launchctl = RecordingLaunchctl(loaded: true)

    var configURL: URL { root.appending(path: "config.json") }

    func context(secret: String = "") -> ServiceContext {
        ServiceContext(
            configURL: configURL, credentials: credentials,
            installer: LaunchAgentInstaller(
                agentsDirectory: root.appending(path: "LaunchAgents"), launchctl: launchctl,
                userID: 501),
            executable: URL(filePath: "/bin/graph-syncd"), workingDirectory: root,
            output: { line in self.out.withLock { $0.append(line) } },
            errorOutput: { line in self.err.withLock { $0.append(line) } },
            readSecret: { secret })
    }

    func run(_ arguments: [String], secret: String = "") async throws -> Int32 {
        await GraphSyncd.execute(try Invocation.parse(arguments), context: context(secret: secret))
    }

    var output: String { out.withLock { $0.joined(separator: "\n") } }
    var errors: String { err.withLock { $0.joined(separator: "\n") } }
}

@Suite struct CommandTests {
    let remote = ["--endpoint", "file:///tmp/remote", "--bucket", "b", "--prefix", "graphs"]

    @Test func addingAndRemovingGraphs() async throws {
        let t = TestContext()
        let local = try await GraphStore.create(at: t.root.appending(path: "local"))
        try await local.addNode("n00000000000")
        #expect(try await t.run(["add-graph", "local"] + remote) == 0)
        #expect(try await local.mode() == .synced)
        #expect(t.output.contains("Switched \(t.root.path)/local from local to synced"))
        let joined = GraphID.random()
        #expect(try await t.run(["add-graph", "new", "--join", joined.hex] + remote) == 0)
        let store = try await GraphStore.open(at: t.root.appending(path: "new"))
        #expect(store.graphID == joined)
        #expect(try await store.mode() == .synced)
        let configuration = try ServiceConfiguration.load(from: t.configURL)
        #expect(configuration.graphs.map(\.directory)
            == ["\(t.root.path)/local", "\(t.root.path)/new"])
        #expect(configuration.graphs[0].endpoint == "file:///tmp/remote")
        // Each change restarts the loaded agent.
        #expect(t.launchctl.recorded.filter { $0.first == "kickstart" }.count == 2)

        #expect(try await t.run(["add-graph", "missing"] + remote) == 64)
        #expect(t.errors.contains("missing is not a SQLite graph"))
        #expect(try await t.run(["add-graph", "new", "--join", joined.hex] + remote) == 1)
        #expect(t.errors.contains("A graph already exists"))
        #expect(try await t.run(
            ["add-graph", "local", "--endpoint", "ftp://x", "--bucket", "b", "--prefix", "p"])
            == 1)

        #expect(try await t.run(["remove-graph", "local"]) == 0)
        #expect(try ServiceConfiguration.load(from: t.configURL).graphs.count == 1)
        #expect(try await t.run(["remove-graph", "local"]) == 1)
        #expect(t.errors.contains("\(t.root.path)/local is not a configured graph"))
    }

    /// The configuration is saved before the graph is switched to synced,
    /// so a failed save leaves the graph as it was.
    @Test func addingSavesTheConfigurationFirst() async throws {
        let t = TestContext()
        let local = try await GraphStore.create(at: t.root.appending(path: "local"))
        #expect(chmod(t.root.path, 0o555) == 0)
        defer { chmod(t.root.path, 0o755) }
        #expect(try await t.run(["add-graph", "local"] + remote) == 1)
        #expect(try await local.mode() == .local)
        #expect(try await t.run(["add-graph", "new", "--join", GraphID.random().hex] + remote) == 1)
        #expect(!GraphStore.isGraph(t.root.appending(path: "new")))
    }

    @Test func credentials() async throws {
        let t = TestContext()
        #expect(try await t.run(["set-credentials", "--access-key-id", "AK"], secret: "\n") == 1)
        #expect(t.errors.contains("No secret access key was given"))
        #expect(try await t.run(
            ["set-credentials", "--access-key-id", "AK"], secret: "s3cret\n") == 0)
        #expect(t.credentials.load() == S3Credentials(accessKeyID: "AK", secretAccessKey: "s3cret"))
        // Adding an object storage graph without credentials warns.
        let t2 = TestContext()
        _ = try await GraphStore.create(at: t2.root.appending(path: "g"))
        #expect(try await t2.run(
            ["add-graph", "g", "--endpoint", "https://e.example", "--bucket", "b", "--prefix", "p"])
            == 0)
        #expect(t2.errors.contains("warning: No object storage credentials are stored"))
    }

    @Test func status() async throws {
        let t = TestContext()
        #expect(try await t.run(["status"]) == 0)
        #expect(t.output.contains("No graphs are configured"))
        let store = try await GraphStore.create(at: t.root.appending(path: "g"))
        #expect(try await t.run(["add-graph", "g"] + remote) == 0)
        try await store.addNode("a00000000000")
        try await store.addNode("b00000000000")
        try await store.setSyncText("last_error", "Could not reach object storage (code 7)")
        try await store.setSyncInteger("clock_offset_ms", -45_000)
        try await store.setSyncInteger("invalid_ops", 2)
        var configuration = try ServiceConfiguration.load(from: t.configURL)
        configuration.add(GraphConfiguration(
            directory: t.root.appending(path: "gone").path, endpoint: "file:///r", bucket: "b",
            region: "auto", prefix: "p"))
        try configuration.save(to: t.configURL)
        #expect(try await t.run(["status"]) == 1)
        let output = t.output
        #expect(output.contains("Launch agent: not installed, loaded"))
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
        #expect(!output.contains("maintenance:"))
        #expect(!output.contains("notice:"))

        // Notices stay until dismissed.
        try await store.addNotice(.dataLost, "The data 00ff was lost")
        _ = try await t.run(["status"])
        #expect(t.output.contains("  notice: data lost before upload: The data 00ff was lost"))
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

    @Test func installAndPlist() async throws {
        let t = TestContext()
        t.launchctl.loaded.withLock { $0 = false }
        #expect(try await t.run(["install"]) == 0)
        let plist = t.root.appending(path: "LaunchAgents/io.github.lehmacdj.graph-syncd.plist")
        #expect(FileManager.default.fileExists(atPath: plist.path))
        #expect(try await t.run(["print-plist"]) == 0)
        #expect(t.output.contains("<string>/bin/graph-syncd</string>"))
        #expect(try await t.run(["uninstall"]) == 0)
        #expect(!FileManager.default.fileExists(atPath: plist.path))
    }

    /// A graph that can't start (its volume is not mounted yet, say) is
    /// tried again with backoff: the service keeps running rather than
    /// exiting successfully, which launchd would not restart.
    @Test func graphsThatCantStartAreRetried() async throws {
        let t = TestContext()
        let directory = t.root.appending(path: "later")
        var configuration = ServiceConfiguration()
        configuration.add(GraphConfiguration(
            directory: directory.path, endpoint: t.root.appending(path: "remote").absoluteString,
            bucket: "b", region: "auto", prefix: "graphs"))
        try configuration.save(to: t.configURL)
        var context = t.context()
        context.policy.retryBase = .milliseconds(20)
        context.policy.retryMax = .milliseconds(20)
        let (stops, stop) = AsyncStream.makeStream(of: String.self)
        let run = Task { [context] in
            try await ServiceRunner(context: context).run(until: stops)
        }
        func eventually(_ what: String, _ condition: () -> Bool) async throws {
            for _ in 0..<1000 where !condition() { try await Task.sleep(for: .milliseconds(10)) }
            #expect(condition(), "\(what)")
        }
        try await eventually("two failed starts") {
            t.errors.components(separatedBy: "Can't sync \(directory.path)").count > 2
        }
        _ = try await GraphStore.create(at: directory, mode: .synced)
        try await eventually("the engine starts") {
            t.errors.contains("Syncing \(directory.path)")
        }
        stop.yield("Test done")
        #expect(try await run.value == 0)
        #expect(t.errors.contains("Test done; stopping"))
    }

    @Test func runWithNothingConfiguredExits() async throws {
        let t = TestContext()
        #expect(try await t.run(["run"]) == 0)
        #expect(t.errors.contains("No graphs are configured"))
    }
}
