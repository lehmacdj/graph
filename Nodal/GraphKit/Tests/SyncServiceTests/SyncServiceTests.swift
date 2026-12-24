import Foundation
@testable import GraphEncryption
import GraphStore
import GraphSync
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

/// The code of an error is what a user can search for and report.
@Test func errorsKeepTheirCodes() throws {
    let graph = GraphID.random()
    let id = KeyID(uncheckedBytes: Data(count: 16))
    for (error, code) in [
        (JunkObject.wrongMagic, "junk, step 1"), (SealingError.contentChanged, "content-changed"),
        (WrongTransferLength(expected: 2, received: 1), "wrong-transfer-length"),
        (InvalidKeyItem(graph: graph, id: id), "invalid-key-item"),
        (InvalidKeyCode(), "invalid-key-code"), (RandomSourceError(status: -50), "OSStatus -50"),
        (BlobDownloadError.notInRemote, "blob-not-in-remote"),
    ] as [(any Error, String)] {
        #expect(describe(error).contains(code))
    }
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
        let app = root.appending(path: "Nodal.app", directoryHint: .isDirectory)
        let executable = app.appending(path: LaunchAgent.embeddedProgram)
        try ProgramLink.point(link, at: executable)
        #expect(ProgramLink.target(link) == executable.path)
        // Pointing again replaces the link; removing keeps another app's.
        try ProgramLink.point(link, at: executable)
        try ProgramLink.remove(link, ifInside: root.appending(path: "Other.app"))
        #expect(ProgramLink.target(link) != nil)
        try ProgramLink.remove(link, ifInside: app)
        #expect(ProgramLink.target(link) == nil)
    }
}

@Suite struct StubTests {
    /// Launchd restarts the service only after it failed, so `run` succeeds.
    @Test func nothingSyncs() {
        #expect(GraphSyncd.main(["graph-syncd", "run"]) == 0)
        #expect(GraphSyncd.main(["ge sync", "add", "g"]) == 1)
        #expect(GraphSyncd.notAvailable.hasSuffix("(sync-not-available)"))
    }
}
