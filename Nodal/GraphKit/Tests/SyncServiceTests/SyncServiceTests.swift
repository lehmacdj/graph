import Foundation
@testable import GraphEncryption
import GraphLogStore
import GraphStore
import GraphSync
import Security
@testable import SyncService
import Synchronization
import Testing

/// The directory of this run's tests, which is removed when the run ends.
private let directoryOfTheRun: URL = {
    atexit { try? FileManager.default.removeItem(at: directoryOfTheRun) }
    return FileManager.default.temporaryDirectory
        .appending(path: "SyncServiceTests-\(UUID().uuidString)", directoryHint: .isDirectory)
}()

func temporaryDirectory() -> URL {
    let url = directoryOfTheRun
        .appending(path: UUID().uuidString, directoryHint: .isDirectory)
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
        (InvalidKeyCode.check, "invalid-key-code"), (RandomSourceError(status: -50), "OSStatus -50"),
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
        #expect(try Invocation.parse(["now", "g"]).command == .now(directory: "g"))
        #expect(try Invocation.parse(["now", "--large-files"]).command
            == .now(directory: nil, sendsLargeFiles: true))
        #expect(try Invocation.parse(["add", "~/Graphs/main"] + remoteWords).command
            == .add(directory: "~/Graphs/main", remote: remote))
        #expect(try Invocation.parse(["add", "g"]).command == .add(directory: "g", remote: nil))
        #expect(try Invocation.parse(["add", "--yes", "g"]).command
            == .add(directory: "g", remote: nil, isAgreed: true))
        var regional = remote
        regional.region = "eu"
        #expect(try Invocation.parse(["add", "g", "--region=eu"] + remoteWords).command
            == .add(directory: "g", remote: regional))
        // The names of objects begin with the prefix and one slash.
        #expect(try Invocation.parse(
            ["add", "g", "--endpoint", "e", "--bucket", "b", "--prefix", "/a/b/"]).command
            == .add(directory: "g", remote: RemoteOptions(endpoint: "e", bucket: "b", prefix: "a/b")))
        let graph = GraphID.random()
        #expect(try Invocation.parse(["join", "g", graph.hex.uppercased()] + remoteWords)
            .command == .join(directory: "g", graphID: graph, remote: remote))
        #expect(try Invocation.parse(["join", "--merge", "g", graph.hex, "--yes"]).command
            == .merge(directory: "g", graphID: graph, remote: nil, isAgreed: true))
        #expect(try Invocation.parse(["join", "g"]).command
            == .join(directory: "g", graphID: nil, remote: nil))
        #expect(throws: ServiceError.self) { try Invocation.parse(["join", "--merge", "g"]) }
        #expect(try Invocation.parse(["rebuild", "g"]).command == .rebuild(directory: "g"))
        #expect(try Invocation.parse(["repair", "g"]).command == .repair(directory: "g"))
        #expect(try Invocation.parse(["repair", "g", "--yes"] + remoteWords).command
            == .repair(directory: "g", remote: remote, isAgreed: true))
        #expect(try Invocation.parse(["pause", "g"]).command == .pause(directory: "g"))
        #expect(try Invocation.parse(["resume", "g"]).command == .resume(directory: "g"))
        #expect(try Invocation.parse(["forget", "g"]).command == .forget(directory: "g"))
        #expect(try Invocation.parse(["forget", "g", "--yes"]).command
            == .forget(directory: "g", isAgreed: true))
        #expect(try Invocation.parse(["retire", "g"]).command
            == .retire(directory: "g", device: nil, isForced: false, isAgreed: false))
        #expect(try Invocation.parse(["retire", "g", "--force"]).command
            == .retire(directory: "g", device: nil, isForced: true, isAgreed: false))
        #expect(try Invocation.parse(["retire", "g", "12ab", "--yes"]).command
            == .retire(directory: "g", device: "12ab", isForced: false, isAgreed: true))
        #expect(try Invocation.parse(["rejoin", "g"]).command == .rejoin(directory: "g"))
        #expect(try Invocation.parse(["all-files", "g", "on"]).command
            == .allFiles(directory: "g", isOn: true))
        #expect(try Invocation.parse(["set-credentials", "--access-key-id", "AK"]).command
            == .setCredentials(accessKeyID: "AK"))
        #expect(try Invocation.parse(["set-credentials"]).command
            == .setCredentials(accessKeyID: nil))
        #expect(try Invocation.parse(["set-credentials", "--bucket", "b", "--endpoint", "e"]).command
            == .setCredentials(bucket: BucketID(endpoint: "e", bucket: "b"), accessKeyID: nil))
        #expect(try Invocation.parse(
            ["set-credentials", "--bucket", "b", "--endpoint", "e", "--region", "r"]).command
            == .setCredentials(
                bucket: BucketID(endpoint: "e", bucket: "b"), region: "r", accessKeyID: nil))
        #expect(throws: ServiceError.self) {
            try Invocation.parse(["set-credentials", "--region", "r"])
        }
        #expect(try Invocation.parse(["print-plist", "--bundle-program", "Contents/MacOS/x"])
            .command == .printPlist(bundleProgram: "Contents/MacOS/x"))
        #expect(try Invocation.parse(["--help"]).command == .help)
        #expect(try Invocation.parse(["help"]).command == .help)
    }

    /// The general options for tests may come anywhere, also after the command.
    @Test func generalOptions() throws {
        #expect(try Invocation.parse([
            "add", "g", "--config", "/c.json", "--no-launchctl", "--credentials-file", "/k.json",
            "--keys-file", "/g.json",
        ]) == Invocation(
            command: .add(directory: "g", remote: nil), configPath: "/c.json",
            skipLaunchctl: true, credentialsPath: "/k.json", keysPath: "/g.json"))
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
        #expect(message(["pause"]) == "pause takes <dir>")
        #expect(message(["status", "a", "b"]) == "status takes [<dir>]")
        #expect(message(["add", "g", "--endpoint", "e", "--bucket", "b"])
            == "add needs --prefix with the other bucket options")
        #expect(message(["add", "g", "--region", "r"])
            == "add needs --endpoint with the other bucket options")
        #expect(message(["status", "--bucket", "b"]) == "status does not take --bucket")
        #expect(message(["add", "g", "--merge"]) == "add does not take --merge")
        #expect(message(["repair", "g", "--into", "n"]) == "repair does not take --into")
        #expect(message(["retire", "g", "12ab", "--force"])
            == "retire takes --force only for this device, without <device>")
        #expect(message(["retire", "g", "--yes"]) == "retire takes --yes only with <device>")
        #expect(message(["set-credentials", "--bucket", "b"])
            == "set-credentials needs --endpoint with --bucket")
        #expect(message(["set-credentials", "--endpoint", "e"])
            == "set-credentials needs --bucket with --endpoint")
        #expect(message(["status", "--config"]) == "--config needs a value")
        #expect(message(["status", "--config", "a", "--config", "b"])
            == "--config is given twice")
        #expect(message(["join", "g", "xyz"])
            == "join needs a graph id of 32 hexadecimal digits, not xyz")
        #expect(message(["join", "g", GraphID.random().hex, "--yes"])
            == "join takes --yes only with --merge")
        #expect(message(["all-files", "g", "maybe"]) == "all-files needs on or off, not maybe")
        // They are gone with the first design.
        for command in ["install", "uninstall", "remove", "reseed"] {
            #expect(message([command, "g"]) == "Unknown command \(command)")
        }
    }

    @Test func programNames() {
        #expect(Invocation.programName(argv0: "ge sync") == "ge sync")
        #expect(Invocation.programName(argv0: "/x/graph-syncd.app/Contents/MacOS/graph-syncd")
            == "graph-syncd")
        #expect(Invocation.programName(argv0: nil) == "graph-syncd")
        let help = Invocation.usage("ge sync")
        #expect(help.contains("  repair <dir>"))
        for hidden in ["  run", "print-plist", "--config", "s-file ", "--no-launchctl"] {
            #expect(!help.contains(hidden))
        }
    }
}

@Suite struct ConfigurationTests {
    let file = ConfigurationFile(url: temporaryDirectory().appending(path: "nested/config.json"))
    let remote = RemoteOptions(endpoint: "https://e", bucket: "b", prefix: "p")

    @Test func changesAreRead() throws {
        #expect(try file.load().graphs.isEmpty)
        let a = GraphConfiguration(directory: "/g/a", ConfiguredGraph(testGraph, remote: remote))
        // The file has whole seconds.
        let b = GraphConfiguration(
            directory: "/g/b",
            ConfiguredGraph(testGraph, remote: remote, pausedSince: Date(timeIntervalSince1970: 1_800_000_000.7)))
        try file.change {
            $0.set(a)
            $0.set(b)
        }
        var a2 = a
        a2.bucket = "other"
        try file.change { $0.set(a2) }
        #expect(try file.load().graphs == [a2, b])
        let text = try String(contentsOf: file.url, encoding: .utf8)
        #expect(text.contains(#""directory" : "/g/b""#))
        // Only a paused entry says so.
        #expect(text.components(separatedBy: #""pausedSince" : "2027-01-15T08:00:00Z""#).count == 2)
        #expect(text.components(separatedBy: "paused").count == 2)
    }

    /// Several programs that change it at once lose nothing.
    @Test func changesAtOnce() async throws {
        await withThrowingTaskGroup(of: Void.self) { group in
            for i in 0..<40 {
                group.addTask { [remote] in
                    // Another value has another lock, as another program does.
                    try ConfigurationFile(url: file.url).change {
                        $0.set(GraphConfiguration(
                            directory: "/g/\(i)", ConfiguredGraph(testGraph, remote: remote)))
                    }
                }
            }
        }
        #expect(Set(try file.load().graphs.map(\.directory)).count == 40)
    }

    /// Programs that change one entry at once lose nothing: each changes what is there then,
    /// not what it read before.
    @Test func entriesAtOnce() async throws {
        let entry = file.entry(directory: "/g")
        #expect(try await entry.read() == nil)
        try await entry.change { [remote] in $0 = ConfiguredGraph(testGraph, remote: remote) }
        let marks = (0..<20).map { _ in RecoveryMark(.rebuild) }
        try await withThrowingTaskGroup(of: Void.self) { group in
            for mark in marks {
                group.addTask { [file] in
                    let one = ConfigurationFile(url: file.url).entry(directory: "/g")
                    _ = try await one.read()
                    try await one.change { $0?.recoveries.append(mark) }
                }
            }
            group.addTask { try await entry.change { $0?.pausedSince = .now } }
            try await group.waitForAll()
        }
        let now = try #require(try await entry.read())
        #expect(Set(now.recoveries.map(\.id)) == Set(marks.map(\.id)))
        #expect(now.isPaused)
        // Another place, although its name looks the same.
        for prefix in ["\u{e9}", "e\u{301}"] {
            try await entry.change { $0?.remote.prefix = prefix }
            #expect(try file.load().graphs[0].prefix.utf8.elementsEqual(prefix.utf8))
        }
    }

    /// A directory is made while the entries are looked through, and then a link leads to it as well.
    /// Each path is looked at once, so that no entry comes out twice: the service would end by it.
    @Test func directoryIsMadeMeanwhile() throws {
        let root = temporaryDirectory(), files = FileManager.default
        try files.createDirectory(at: root, withIntermediateDirectories: true)
        let directory = root.appending(path: "g"), link = root.appending(path: "link")
        try files.createSymbolicLink(at: link, withDestinationURL: directory)
        var configuration = ServiceConfiguration()
        for url in [directory, link] {
            configuration.set(
                GraphConfiguration(directory: url.path, ConfiguredGraph(testGraph, remote: remote)))
        }
        var looks: [String] = []
        let found = configuration.entries { path in
            defer { try? files.createDirectory(at: directory, withIntermediateDirectories: false) }
            looks.append(path)
            return FileID(path)
        }
        #expect(looks == [directory.path, link.path])
        #expect(found == configuration.graphs)
        // Now they are the same, and the first one counts.
        #expect(configuration.entries == [configuration.graphs[0]])
        #expect(configuration.withoutAGraph == [configuration.graphs[0]])
        #expect(configuration.directories == [directory.path])
    }

    /// A newer version can have other kinds of recoveries, and more to say of them.
    @Test func marks() async throws {
        let text = """
            {"graphs": [{"directory": "/g", "graph": "\(testGraph.hex)", "endpoint": "https://e", "bucket": "b", "region": "auto",
              "prefix": "p", "recoveries": [
                {"id": "one", "kind": "polish", "since": "2027-01-15T08:00:00Z", "future": [1]}]}]}
            """
        try FileManager.default.createDirectory(
            at: file.url.deletingLastPathComponent(), withIntermediateDirectories: true)
        try Data(text.utf8).write(to: file.url)
        let entry = file.entry(directory: "/g"), mark = RecoveryMark(.move)
        try await entry.change { $0?.recoveries.append(mark) }
        typealias Object = [String: Any]
        func recoveries() throws -> [NSDictionary]? {
            let json = try JSONSerialization.jsonObject(with: Data(contentsOf: file.url)) as? Object
            return (json?["graphs"] as? [Object])?.first?["recoveries"] as? [NSDictionary]
        }
        #expect(try recoveries() == [
            ["id": "one", "kind": "polish", "since": "2027-01-15T08:00:00Z", "future": [1]],
            ["id": mark.id, "kind": "move", "since": mark.since.ISO8601Format()],
        ])
        #expect(try await entry.read()?.recoveries.last == mark)
        try await entry.change { $0?.recoveries = [] }
        #expect(try recoveries() == nil)
    }

    @Test func brokenFile() throws {
        let url = temporaryDirectory().appending(path: "config.json")
        try Data("{\"graphs\": 1}".utf8).write(to: url)
        #expect {
            _ = try ConfigurationFile(url: url).load()
        } throws: { error in
            let text = (error as? ServiceError)?.description ?? ""
            return text.hasPrefix("Can't use the file \(url.path): ")
                && text.contains("invalid JSON: graphs is a value of another kind")
                && text.hasSuffix("(NSCocoaErrorDomain 4864) (unusable-file)")
        }
        // It is the user's to mend, and nothing writes over it.
        #expect(throws: ServiceError.self) { try ConfigurationFile(url: url).change { _ in } }
        #expect(try String(contentsOf: url, encoding: .utf8).contains(": 1}"))
    }

    /// `ge` reads the same cases (DAL/Log/ServiceConfigurationSpec.hs).
    @Test func sharedEntries() throws {
        typealias Object = [String: Any]
        let shared = URL(filePath: #filePath)
            .appending(path: "../../../../../shared/service-configuration.json").standardized
        let all = try JSONSerialization.jsonObject(with: Data(contentsOf: shared)) as? Object
        let cases = try #require(all?["cases"] as? [Object])
        #expect(cases.count > 10)
        for test in cases {
            let name = test["name"] as? String ?? "", entry = try #require(test["entry"])
            try write(["graphs": [entry]])
            let read = try file.load()
            #expect(read.unreadable.map(\.reason) == [test["reason"] as? String].compactMap(\.self),
                "\(name)")
            #expect(read.graphs.count == 1 - read.unreadable.count, "\(name)")
            let path = (entry as? Object)?["directory"] as? String ?? ""
            let isUsable = path.hasPrefix("/") && !path.contains("\0")
            #expect((read.graphs.map(\.directory) + read.unreadable.compactMap(\.directory))
                == (isUsable ? [path] : []), "\(name)")
        }
    }

    @Test func origins() async throws {
        typealias Object = [String: Any]
        let place = GraphPlace(testGraph, remote.remote)
        let entry = file.entry(directory: "/g"), other = GraphID.random()
        for origin in [
            GraphOrigin(.move, from: GraphPlace(testGraph, remote.remote), to: place, device: .random()),
            GraphOrigin(
                .merge(key: .random()), from: GraphPlace(other, nil), to: place, device: .random()),
        ] {
            try await entry.change { [remote] in
                $0 = ConfiguredGraph(testGraph, remote: remote, origin: origin)
            }
            #expect(try await entry.read()?.origin == origin)
        }
        // What a newer version has there stays, until the origin goes.
        var json = try #require(
            try JSONSerialization.jsonObject(with: Data(contentsOf: file.url)) as? Object)
        var graphs = try #require(json["graphs"] as? [Object])
        var origin = try #require(graphs[0]["origin"] as? Object)
        origin["future"] = [1]
        graphs[0]["origin"] = origin
        json["graphs"] = graphs
        try write(json)
        try await entry.change { $0?.pausedSince = .now }
        #expect(try String(contentsOf: file.url, encoding: .utf8).contains("future"))
        try await entry.change { $0?.origin = nil }
        #expect(try !String(contentsOf: file.url, encoding: .utf8).contains("origin"))
    }

    /// Nobody knows what the one that can't be read meant.
    @Test(arguments: [false, true]) func entryBesideAnUnreadableOne(isFirst: Bool) throws {
        let good: [String: Any] = [
            "directory": "/g", "graph": testGraph.hex, "endpoint": "https://e", "bucket": "b",
            "region": "auto", "prefix": "p",
            "recoveries": [["id": "x", "kind": "move", "since": "2027-01-15T08:00:00Z"]],
        ]
        let bad: [String: Any] = ["directory": "/g", "pausedSince": 1]
        try write(["graphs": isFirst ? [bad, good] : [good, bad]])
        var read = try file.load()
        #expect(read.graph(directory: "/g") == nil)
        #expect(read.unreadable(directory: "/g")?.reason == "it has no graph")
        #expect(read.directories == ["/g"])
        let remote = read.graphs[0].remote
        let losses = read.losses("/g", replacedBy: remote)
        #expect(losses.count == 1)
        #expect(losses[0].contains("It had a pause and the mark of a recovery, which is lost"))
        #expect(read.losses("/h", replacedBy: remote).isEmpty)
        read.set(GraphConfiguration(directory: "/g", ConfiguredGraph(testGraph, remote: read.graphs[0].remote)))
        #expect(read.graphs.count == 1 && read.unreadable.isEmpty)
        #expect(read.graph(directory: "/g")?.graph.isStopped == false)
        #expect(read.losses("/g", replacedBy: remote).isEmpty)
    }

    /// The database doesn't know the region, so nobody else could say that it is lost.
    @Test func lostRegion() throws {
        try write(["graphs": [
            ["directory": "/g", "region": "eu-west-1"], ["directory": "/h", "region": "a?sig=secret"],
        ]])
        let read = try file.load()
        var remote = RemoteOptions(endpoint: "https://e", bucket: "b", prefix: "p", region: "auto")
        let losses = read.losses("/g", replacedBy: remote)
        #expect(losses.count == 1)
        #expect(losses[0].contains("the region eu-west-1, and the new one has auto"))
        #expect(losses[0].hasSuffix(
            "`ge sync add /g --endpoint https://e --bucket b --prefix p --region eu-west-1` puts it back "
                + "(region-lost)"))
        #expect(read.losses("/h", replacedBy: remote).isEmpty)
        remote.region = "eu-west-1"
        #expect(read.losses("/g", replacedBy: remote).isEmpty)
    }

    /// Fractions and offsets are the same moments as in `ge`.
    @Test func times() {
        let time = strictTime("2028-02-29T10:05:00Z")
        #expect(time == Date(timeIntervalSince1970: 1_835_431_500))
        #expect(strictTime("2028-02-29T00:35:00-09:30") == time)
        #expect(strictTime("2028-03-01T00:05:00.000+14:00") == time)
        #expect(strictTime("2028-02-29T10:05:00.25Z") == time.map { $0 + 0.25 })
    }

    private func write(_ json: [String: Any]) throws {
        try FileManager.default.createDirectory(
            at: file.url.deletingLastPathComponent(), withIntermediateDirectories: true)
        try JSONSerialization.data(withJSONObject: json).write(to: file.url)
    }

    /// One that can't be read doesn't affect the others, and stays as it is.
    @Test func unreadableEntries() throws {
        typealias Object = [String: Any]
        let good: Object = [
            "directory": "/g", "graph": testGraph.hex, "endpoint": "https://e", "bucket": "b",
            "region": "auto", "prefix": "p",
        ]
        let bad: Object = [
            "directory": "/bad", "bucket": ["x", 1.5, NSNull()], "pausedSince": "?", "future": [1],
        ]
        let nameless: Object = ["endpoint": 3]
        try write(["graphs": [bad, good, nameless, "text"]])
        func entries() throws -> [NSObject] {
            let json = try JSONSerialization.jsonObject(with: Data(contentsOf: file.url)) as? Object
            return try #require(json?["graphs"] as? [NSObject])
        }
        let read = try file.load()
        #expect(read.graphs.map(\.directory) == ["/g"])
        #expect(read.unreadable.map(\.directory) == ["/bad", nil, nil])
        #expect(read.unreadable(directory: "/bad")?.reason == "it has no graph")
        #expect(read.unreadable(directory: "/g") == nil && read.graph(directory: "/bad") == nil)

        let remote = RemoteOptions(endpoint: "https://e", bucket: "b", prefix: "new")
        try file.change { $0.set(GraphConfiguration(directory: "/h", ConfiguredGraph(testGraph, remote: remote))) }
        #expect(try entries().filter { [bad as NSObject, nameless as NSObject, "text" as NSObject].contains($0) }
            .count == 3)
        #expect(try file.load().graphs.map(\.directory) == ["/g", "/h"])

        // Its successor has what a newer version wrote there.
        try file.change { $0.set(GraphConfiguration(directory: "/bad", ConfiguredGraph(testGraph, remote: remote))) }
        #expect(try file.load().unreadable.map(\.directory) == [nil, nil])
        let new = try #require(try entries().compactMap { $0 as? Object }
            .first { $0["directory"] as? String == "/bad" })
        #expect(new["future"] as? [Int] == [1] && new["prefix"] as? String == "new")
        #expect(new["pausedSince"] == nil)
    }

    @Test func paths() {
        let base = URL(filePath: "/work/dir", directoryHint: .isDirectory)
        #expect(absolutePath("g", relativeTo: base) == "/work/dir/g")
        #expect(absolutePath("../g", relativeTo: base) == "/work/dir/../g")
        #expect(absolutePath("/abs/g", relativeTo: base) == "/abs/g")
        #expect(absolutePath("~/g", relativeTo: base)
            == FileManager.default.homeDirectoryForCurrentUser.appending(path: "g").path)
        // Nothing is there.
        #expect(realPath("/work/dir/../g/") == "/work/g")
        #expect(realPath("/abs/./g") == "/abs/g")
        #expect(realPath("/../abs") == "/abs")
        #expect(realPath("/") == "/")
        #expect(realPath("/tmp/none") == "/private/tmp/none")
        #expect(realPath("/tmp/../none") == "/private/none")
    }

    @Test func objectStores() throws {
        var graph = RemoteOptions(endpoint: "file:///tmp/remote", bucket: "b-1", prefix: "p")
        #expect(!graph.needsCredentials)
        let files = try graph.objectStore { throw ServiceError.accessKeyIDNeeded }
        #expect((files as? FileSystemObjectStore)?.directory.path == "/tmp/remote/b-1")
        graph.endpoint = "https://acct.r2.cloudflarestorage.com"
        #expect(graph.needsCredentials)
        #expect(throws: ServiceError.accessKeyIDNeeded) {
            _ = try graph.objectStore { throw ServiceError.accessKeyIDNeeded }
        }
        let s3 = try graph.objectStore { S3Credentials(accessKeyID: "a", secretAccessKey: "s") }
        #expect((s3 as? S3ObjectStore)?.configuration.bucket == "b-1")
        for endpoint in ["https://a.blob.core.windows.net", "https://A.blob.core.windows.net/"] {
            graph.endpoint = endpoint
            let azure = try graph.objectStore {
                S3Credentials(accessKeyID: "p", secretAccessKey: "sv=2024-11-04&si=p&sr=c&sig=x")
            }
            #expect((azure as? AzureObjectStore)?.container == "b-1")
            #expect(throws: AzureSASError.unreadable) {
                _ = try graph.objectStore { S3Credentials(accessKeyID: "a", secretAccessKey: "s") }
            }
        }
        for endpoint in [
            "http://a.blob.core.windows.net", "http://a.blob.core.windows.net:80", "https://a.blob.core.windows.net/b",
        ] {
            graph.endpoint = endpoint
            #expect(throws: ServiceError.invalidAzureEndpoint) { try graph.checkEndpoint() }
        }
        for endpoint in [
            "https://acct.r2.cloudflarestorage.com/b-1", "https://acct.eu.r2.cloudflarestorage.com/b-1/",
            "https://s3.eu-west-1.amazonaws.com/b-1",
        ] {
            graph.endpoint = endpoint
            #expect(throws: ServiceError.endpointWithPath(endpoint)) { try graph.checkEndpoint() }
        }
        for endpoint in ["https://acct.r2.cloudflarestorage.com/", "https://s3.example/storage"] {
            graph.endpoint = endpoint
            try graph.checkEndpoint()
        }
        // Only on this machine.
        graph.endpoint = "azure+http://a.example"
        #expect(throws: ServiceError.invalidEndpoint("azure+http://a.example")) {
            try graph.checkEndpoint()
        }
        graph.endpoint = "ftp://x"
        #expect(throws: ServiceError.invalidEndpoint("ftp://x")) {
            _ = try graph.objectStore { throw ServiceError.accessKeyIDNeeded }
        }
    }

    /// On every provider. One that is used already still opens.
    @Test(arguments: [
        "file:///tmp/remote", "https://acct.r2.cloudflarestorage.com", "https://a.blob.core.windows.net",
    ]) func prefixes(endpoint: String) throws {
        func remote(_ prefix: String) -> RemoteOptions {
            RemoteOptions(endpoint: endpoint, bucket: "b-1", prefix: prefix)
        }
        for prefix in ["", "p", "Graphs/my-graphs_2/v1.0", ".a/..b", "-"] {
            try remote(prefix).checkPrefix()
        }
        let (dot, empty) = ("ends with a dot, which some object storage leaves out",
            "it has an empty part, since two \"/\" follow each other")
        for (prefix, fault) in [
            ("a.", "its part \"a.\" \(dot)"), ("a./b", "its part \"a.\" \(dot)"),
            (".", "its part \".\" \(dot)"), ("a/../b", "its part \"..\" \(dot)"), ("a//b", empty),
            ("my graphs", "its part \"my graphs\" has a space"),
            ("a/\u{fc}ber/c d", "its part \"\u{fc}ber\" has \"\u{fc}\""),
            ("u\u{308}ber", "its part \"u\u{308}ber\" has \"u\u{308}\""),
            ("a/\u{308}", "its part \"\u{308}\" has \"\u{308}\""),
            ("a\\b", "its part \"a\\b\" has \"\\\""), ("50%", "its part \"50%\" has \"%\""),
            ("a\u{1}b", "its part \"a?b\" has a character that can't be shown, U+0001"),
            ("a\r\nb", "its part \"a??b\" has a character that can't be shown, U+000D"),
            ("a\u{a0}b", "its part \"a?b\" has a character that can't be shown, U+00A0"),
        ] {
            let error = #expect(throws: ServiceError.self) { try remote(prefix).checkPrefix() }
            let text = try #require(error).description
            #expect(text.contains("can't be used: \(fault). Between"), "\(text)")
            #expect(text.hasSuffix("end with a dot (invalid-prefix)"), "\(text)")
            #expect(!text.unicodeScalars.contains { $0.value < 32 })
            try remote(prefix).checkEndpoint()
        }
        #expect(throws: ServiceError.endpointWithQuery) { try remote("sv=1&sig=x").checkPrefix() }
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
        let one = BucketID(endpoint: "https://e", bucket: "b")
        let other = BucketID(endpoint: "https://e", bucket: "c")
        #expect(try store.load(for: one) == nil)
        #expect(try store.accessKeyID(for: one) == nil)
        try store.save(S3Credentials(accessKeyID: "AK", secretAccessKey: "s"), for: one)
        try store.save(S3Credentials(accessKeyID: "BK", secretAccessKey: "t"), for: other)
        #expect(try store.load(for: one) == S3Credentials(accessKeyID: "AK", secretAccessKey: "s"))
        #expect(try store.accessKeyID(for: other) == "BK")
        let mode = try FileManager.default.attributesOfItem(atPath: url.path)[.posixPermissions]
        #expect(mode as? Int == 0o600)
        #expect(Set(try store.buckets()) == [one, other])
    }

    @Test func fileOfKeys() throws {
        let url = temporaryDirectory().appending(path: "keys.json")
        let store = FileGraphKeyStore(url: url), graph = GraphID.random()
        let one = GraphKeys(graph: graph, key: try .random())
        let other = GraphKeys(graph: graph, key: try .random())
        #expect(try store.items(of: graph).isEmpty)
        try store.add(one)
        try store.add(other)
        try store.add(GraphKeys(graph: .random(), key: try .random()))
        #expect(try FileGraphKeyStore(url: url).items(of: graph)
            == [one.id: one.key.bytes, other.id: other.key.bytes])
        let mode = try FileManager.default.attributesOfItem(atPath: url.path)[.posixPermissions]
        #expect(mode as? Int == 0o600)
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
            "KeepAlive": true,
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

    @Test(arguments: [
        ("/Applications/Nodal.app", true),
        ("/Applications/Nodal.app/", true),
        ("/Applications/Old/../Nodal.app", true),
        ("/Applications/Nodal 2.app", false),
        ("/Users/me/Applications/Nodal.app", false),
        ("/Users/me/DerivedData/Build/Products/Debug-maccatalyst/Nodal.app", false),
        // where macOS runs an app that it doesn't trust yet
        ("/private/var/folders/x/T/AppTranslocation/1/d/Nodal.app", false),
    ])
    func onlyTheInstalledAppOwnsTheService(path: String, owns: Bool) {
        #expect(LaunchAgent.isOwned(byAppAt: URL(filePath: path)) == owns)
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

/// Changes the only entry of a configuration file as an edit by hand does.
func changeEntry(in url: URL, _ change: (inout [String: Any]) -> Void) throws {
    typealias Object = [String: Any]
    var file = try #require(
        try JSONSerialization.jsonObject(with: Data(contentsOf: url)) as? Object)
    var graphs = try #require(file["graphs"] as? [Object])
    #expect(graphs.count == 1)
    change(&graphs[0])
    file["graphs"] = graphs
    try JSONSerialization.data(withJSONObject: file).write(to: url)
}
