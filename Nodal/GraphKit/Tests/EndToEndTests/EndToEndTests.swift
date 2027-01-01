import CSQLite
import Foundation
import GraphEncryption
import GraphLog
import GraphLogStore
import GraphStore
import Testing

/// Locates this test bundle, next to which the program is built. It isn't the app: macOS checks
/// each newly built app when it first starts, which has blocked every other program.
private final class BundleMarker {}

private let executable = Bundle(for: BundleMarker.self).bundleURL.deletingLastPathComponent()
    .appending(path: "graph-syncd-for-tests")

/// A `ge`, for the tests that need one.
private let pathOfGe = ProcessInfo.processInfo.environment["GE"]
private let needsGe = ConditionTrait.enabled(
    if: pathOfGe != nil, "GE doesn't name a ge (see GraphKit's README)")

/// The directory of this run's tests, which is removed when the run ends.
private let directoryOfTheRun: URL = {
    atexit { try? FileManager.default.removeItem(at: directoryOfTheRun) }
    return FileManager.default.temporaryDirectory
        .appending(path: "graph-syncd-\(UUID().uuidString)", directoryHint: .isDirectory)
}()

private func newDirectory() throws -> URL {
    let url = directoryOfTheRun
        .appending(path: UUID().uuidString, directoryHint: .isDirectory)
    try FileManager.default.createDirectory(at: url, withIntermediateDirectories: true)
    return url
}

private extension LogStore.Options {
    static let test = LogStore.Options(program: "test")
}

/// One device: a configuration, keys and credentials in files of its own. The test edits its
/// graphs in this process, as `ge` does in another one than the service.
private final class Device {
    let root: URL
    let bucket: URL
    /// The keys of a graph reach every device of a person, if the devices share this file.
    let keys: URL
    private var processes: [Process] = []
    private var logs = 0

    init(sharing other: Device? = nil, sharesKeys: Bool = true) throws {
        root = try newDirectory()
        bucket = other?.bucket ?? root.appending(path: "remote", directoryHint: .isDirectory)
        keys = (sharesKeys ? other?.keys : nil) ?? root.appending(path: "keys.json")
    }

    /// Ends only what this has started.
    deinit {
        for process in processes where process.isRunning {
            kill(process.processIdentifier, SIGCONT)
            process.terminate()
        }
    }

    var remote: [String] {
        ["--endpoint", bucket.absoluteString, "--bucket", "b", "--prefix", "p"]
    }
    /// Where `ge` looks for it, with `root` as the home directory.
    var configuration: URL {
        root.appending(path: "Library/Application Support/graph-syncd/config.json")
    }

    /// Starts the program, with its output in a file.
    /// - Parameter terminal: standard input, instead of the text.
    /// - Parameter other: instead of the file.
    func start(
        _ arguments: [String], input: String? = nil, terminal: FileHandle? = nil,
        output other: FileHandle? = nil
    ) throws -> (process: Process, log: URL) {
        logs += 1
        let log = root.appending(path: "\(logs).log")
        FileManager.default.createFile(atPath: log.path, contents: nil)
        let process = Process()
        process.executableURL = executable
        process.currentDirectoryURL = root
        process.arguments = arguments + options
        let output = try other ?? FileHandle(forWritingTo: log)
        (process.standardOutput, process.standardError) = (output, output)
        if let terminal {
            process.standardInput = terminal
            try process.run()
        } else if let input {
            let pipe = Pipe()
            process.standardInput = pipe
            try process.run()
            try pipe.fileHandleForWriting.write(contentsOf: Data(input.utf8))
            try pipe.fileHandleForWriting.close()
        } else {
            process.standardInput = FileHandle.nullDevice
            try process.run()
        }
        processes.append(process)
        return (process, log)
    }

    /// - Parameter posting: as for `eventually`.
    func run(
        _ arguments: [String], input: String? = nil, posting: Bool = true
    ) async throws -> (status: Int32, text: String) {
        let (process, log) = try start(arguments, input: input)
        try await end(of: process, posting: posting)
        return (process.terminationStatus, try String(contentsOf: log, encoding: .utf8))
    }

    /// Starts a command that asks a question, and waits until it does or ends.
    func ask(_ arguments: [String]) async throws -> Question {
        var (master, slave) = (Int32(0), Int32(0))
        try #require(openpty(&master, &slave, nil, nil, nil) == 0)
        let terminal = FileHandle(fileDescriptor: slave, closeOnDealloc: true)
        let (process, log) = try start(arguments, terminal: terminal)
        let question = Question(
            process: process, log: log,
            keyboard: FileHandle(fileDescriptor: master, closeOnDealloc: true), terminal: terminal)
        try await question.appears()
        return question
    }

    /// Nothing that belongs to the user is read or changed with these.
    private var options: [String] {
        [
            "--config", configuration.path, "--no-launchctl", "--keys-file", keys.path,
            "--credentials-file", root.appending(path: "credentials.json").path,
        ]
    }

    /// Runs `ge` with these arguments, and `ge sync` with this service.
    func ge(_ arguments: [String]) async throws -> (status: Int32, text: String) {
        logs += 1
        let log = root.appending(path: "\(logs).log")
        FileManager.default.createFile(atPath: log.path, contents: nil)
        let process = Process()
        process.executableURL = URL(filePath: try #require(pathOfGe))
        process.currentDirectoryURL = root
        process.arguments = arguments + (arguments.first == "sync" ? options : [])
        process.environment = ProcessInfo.processInfo.environment.merging([
            "HOME": root.path, "XDG_DATA_HOME": root.appending(path: "xdg").path,
            "GRAPH_SYNCD": executable.path,
        ]) { $1 }
        let output = try FileHandle(forWritingTo: log)
        (process.standardOutput, process.standardError) = (output, output)
        process.standardInput = FileHandle.nullDevice
        try process.run()
        processes.append(process)
        try await end(of: process)
        return (process.terminationStatus, try String(contentsOf: log, encoding: .utf8))
    }

    func remote(prefix: String) -> [String] { Array(remote.dropLast()) + [prefix] }

    func open() throws -> LogStore {
        try LogStore(at: root.appending(path: "g"), options: .test)
    }

    func create() async throws -> LogStore {
        let store = try LogStore.create(at: root.appending(path: "g"), options: .test)
        _ = try await addNode(store)
        return store
    }
}

/// A command that has asked on a terminal.
private struct Question {
    let process: Process
    let log: URL
    let keyboard: FileHandle
    let terminal: FileHandle

    func text() throws -> String { try String(contentsOf: log, encoding: .utf8) }

    /// Waits for the question, the first or a later one.
    func appears(_ times: Int = 1) async throws {
        try await eventually("it asks") {
            let asked = try text().components(separatedBy: "[y/N] ").count - 1
            return asked >= times || !process.isRunning
        }
        let text = try text()
        try #require(process.isRunning, "\(text)")
    }

    func type(_ line: String) throws { try keyboard.write(contentsOf: Data("\(line)\n".utf8)) }

    func answer(_ line: String) async throws -> (status: Int32, text: String) {
        try type(line)
        try await end(of: process)
        return (process.terminationStatus, try text())
    }
}

private func end(of process: Process, posting: Bool = true) async throws {
    try await eventually("the program ends", within: .seconds(90), posting: posting) {
        !process.isRunning
    }
}

@discardableResult
private func addNode(_ store: LogStore, _ data: DataContent? = nil) async throws -> NodeID {
    try await store.write {
        let node = try $0.createNode()
        if let data { _ = try $0.setData(data, of: node) }
        return node
    }
}

/// Waits until this holds. A change of the configuration makes the services look at once for
/// what others have sent, so this says that there was one.
/// - Parameter posting: false if the services have to notice something by themselves.
private func eventually(
    _ comment: Comment, within time: Duration = .seconds(40), posting: Bool = true,
    sourceLocation: SourceLocation = #_sourceLocation, _ condition: () async throws -> Bool
) async throws {
    let end = ContinuousClock.now + time
    while ContinuousClock.now < end {
        if try await condition() { return }
        if posting {
            DarwinNotification.post("io.github.lehmacdj.graph-syncd.configuration-changed")
        }
        try await Task.sleep(for: .milliseconds(posting ? 200 : 5))
    }
    try #require(try await condition(), comment, sourceLocation: sourceLocation)
}

/// Stops the service where it is, but not in a transaction, which would keep every other
/// program from writing.
private func suspend(_ service: Process, syncing store: LogStore) async throws {
    var db: OpaquePointer?
    defer { sqlite3_close(db) }
    try #require(sqlite3_open(store.directory.appending(path: "graph.sqlite3").path, &db) == SQLITE_OK)
    try await eventually("the service is between two transactions", posting: false) {
        kill(service.processIdentifier, SIGSTOP)
        try await Task.sleep(for: .milliseconds(20))
        if sqlite3_exec(db, "BEGIN IMMEDIATE; ROLLBACK", nil, nil, nil) == SQLITE_OK { return true }
        kill(service.processIdentifier, SIGCONT)
        return false
    }
}

/// A device whose service syncs a graph and has sent everything.
private func syncing(nodes: Int = 1) async throws -> (Device, LogStore, service: Process) {
    let device = try Device()
    let store = try await device.create()
    try await store.write { for _ in 1..<max(nodes, 2) { _ = try $0.createNode() } }
    #expect(try await device.run(["add", "g"] + device.remote).status == 0)
    let service = try device.start(["run"]).process
    try await eventually("everything is sent", posting: false) {
        try await store.unsentChanges().count == 0
    }
    return (device, store, service)
}

/// What `swift test` has built: the service, and the bundles of tests, each a process of its own.
@Suite struct ProgramTests {
    @Test func haveOnlyOurSQLite() throws {
        var root = URL(filePath: #filePath)
        for _ in 0..<5 { root.deleteLastPathComponent() }
        let products = executable.deletingLastPathComponent()
        let bundles = try FileManager.default.contentsOfDirectory(
            at: products, includingPropertiesForKeys: nil
        ).filter { $0.pathExtension == "xctest" }
        #expect(!bundles.isEmpty)
        for program in [executable] + bundles {
            let process = Process(), output = Pipe()
            process.executableURL = root.appending(path: "scripts/check-sqlite.sh")
            process.arguments = [program.path]
            (process.standardOutput, process.standardError) = (output, output)
            try process.run()
            let said = try output.fileHandleForReading.readToEnd() ?? Data()
            let text = String(decoding: said, as: UTF8.self)
            process.waitUntilExit()
            #expect(process.terminationStatus == 0, "\(text)")
        }
    }
}

/// The engine and the commands in processes of their own, with a bucket in a directory.
@Suite(.serialized) struct EndToEndTests {
    @Test func twoDevicesSync() async throws {
        let first = try Device(), second = try Device(sharing: first)
        let one = try await first.create()
        let id = try await one.graphID().hex
        let add = try await first.run(["add", "g"] + first.remote)
        #expect(add.status == 0, "\(add.text)")
        let service = try first.start(["run"])
        try await eventually("everything is sent") { try await one.unsentChanges().count == 0 }

        _ = try second.start(["run"])
        let join = try await second.run(["join", "g", id] + first.remote)
        #expect(join.status == 0, "\(join.text)")
        #expect(join.text.contains("is complete"))
        let two = try second.open()
        #expect(try await two.nodes() == one.nodes())

        // Edits go both ways, and files when somebody wants them.
        try await addNode(two)
        try await eventually("an edit of the second") { try await one.nodes() == two.nodes() }
        let content = Data(repeating: 7, count: 100_000)
        let file = try one.content(content), hash = try #require(file.hash)
        try await addNode(one, file)
        try await eventually("an edit of the first") { try await one.nodes() == two.nodes() }
        #expect(!two.blobs.contains(hash))
        try await two.want(hash)
        try await eventually("a file") { two.blobs.contains(hash) }

        let status = try await first.run(["status"])
        #expect(status.status == 0)
        #expect(status.text.contains("engine: running"), "\(status.text)")

        // What is written right before the end is still sent.
        try await addNode(one)
        service.process.terminate()
        try await end(of: service.process)
        #expect(service.process.terminationStatus == 0)
        #expect(try await one.unsentChanges().count == 0)
        #expect(try !EngineLock.isHeld(graph: one.directory))
        try await eventually("the last edit") { try await one.nodes() == two.nodes() }
    }

    /// The service is killed while it sends, and another one goes on. A second service waits.
    @Test func serviceIsKilled() async throws {
        let first = try Device(), second = try Device(sharing: first)
        let one = try await first.create()
        let id = try await one.graphID().hex
        #expect(try await first.run(["add", "g"] + first.remote).status == 0)
        for round in 0..<4 {
            for i in 0..<20 {
                let content = Data((0..<20_000).map { UInt8(truncatingIfNeeded: $0 &* (i + 1) + round) })
                try await addNode(one, try one.content(content))
            }
            let service = try first.start(["run"])
            try await eventually("it runs") { try EngineLock.isHeld(graph: one.directory) }
            try await Task.sleep(for: .milliseconds(150 * round))
            kill(service.process.processIdentifier, SIGKILL)
            try await end(of: service.process)
            #expect(try !EngineLock.isHeld(graph: one.directory))
        }
        let running = try first.start(["run"])
        let waiting = try first.start(["run"])
        try await eventually("everything is sent") { try await one.unsentChanges().count == 0 }
        #expect(waiting.process.isRunning)
        _ = try second.start(["run"])
        #expect(try await second.run(["join", "g", id] + first.remote).status == 0)
        #expect(try await second.open().nodes() == one.nodes())
        // Whichever of the two has the graph, the other one takes over.
        kill(running.process.processIdentifier, SIGKILL)
        try await end(of: running.process)
        try await eventually("the other takes over") { try EngineLock.isHeld(graph: one.directory) }
        try await addNode(one)
        try await eventually("it sends") { try await one.unsentChanges().count == 0 }
        #expect(try await one.notices().isEmpty)
    }

    /// Commands while the service works.
    @Test func commandsBesideTheService() async throws {
        let device = try Device()
        let store = try await device.create()
        #expect(try await device.run(["add", "g"] + device.remote).status == 0)
        _ = try device.start(["run"])
        for _ in 0..<50 { try await addNode(store) }
        let nodes = try await store.nodes()
        let repair = try await device.run(["repair", "g"])
        #expect(repair.status == 0)
        #expect(repair.text.contains("this device holds"), "\(repair.text)")
        for _ in 0..<3 {
            let rebuild = try await device.run(["rebuild", "g"])
            #expect(rebuild.status == 0, "\(rebuild.text)")
            #expect(try await store.nodes() == nodes)
        }
        let pause = try await device.run(["pause", "g"])
        #expect(pause.status == 0, "\(pause.text)")
        #expect(try !EngineLock.isHeld(graph: store.directory))
        try await addNode(store)
        try await Task.sleep(for: .seconds(1))
        #expect(try await store.unsentChanges().count == 1)
        #expect(try await device.run(["resume", "g"]).status == 0)
        try await eventually("it goes on") { try await store.unsentChanges().count == 0 }
    }

    /// An interruption ends a wait, and leaves nothing stopped.
    @Test func interruptions() async throws {
        let (device, store, service) = try await syncing()
        // It keeps the lock, and does nothing.
        try await suspend(service, syncing: store)
        for (command, shown) in [("repair", "Reading what the bucket holds"), ("rebuild", "Waiting until")] {
            let (process, log) = try device.start([command, "g"])
            func text() throws -> String { try String(contentsOf: log, encoding: .utf8) }
            try await eventually("it waits") { try text().contains(shown) }
            process.interrupt()
            try await end(of: process)
            #expect(process.terminationReason == .exit)
            #expect(process.terminationStatus == 130)
            #expect(try text().contains("(interrupted)"))
        }
        #expect(!(try String(contentsOf: device.configuration, encoding: .utf8)).contains("recoveries"))
        kill(service.processIdentifier, SIGCONT)
        try await eventually("the repair goes on") { try await store.syncState().repair == nil }
    }

    // MARK: Merging and moving

    @Test func mergesALocalGraph() async throws {
        let (device, target, _) = try await syncing()
        let other = try Device(sharing: device)
        let id = try await target.graphID()
        let source = try await other.create()
        let node = try await addNode(source, try source.content(Data(repeating: 3, count: 50_000)))
        let before = try await source.syncState()
        let words = ["join", "--merge", "g", id.hex] + device.remote
        // There is no terminal.
        let refused = try await other.run(words)
        #expect(refused.status == 1)
        #expect(refused.text.contains("(graph \(before.graph.hex)) isn't synced. The merge makes it"))
        #expect(refused.text.contains("bucket b prefix p, and sends everything"))
        #expect(refused.text.hasSuffix("(needs-confirmation)\n"))
        let declined = try await other.ask(words).answer("n")
        #expect(declined.status == 1)
        #expect(declined.text.hasSuffix("Nothing was changed (declined)\n"))
        #expect(try await source.syncState().isPlace(of: before))
        #expect(!FileManager.default.fileExists(atPath: other.configuration.path))

        // No service runs there yet, so the merge waits for one.
        let merged = try await other.ask(words).answer("y")
        #expect(merged.status == 0, "\(merged.text)")
        #expect(merged.text.contains("The merge goes on when it does"))
        #expect(merged.text.contains("(sync-service-not-running)"))
        #expect(try await source.syncState().isPlace(of: before))
        #expect(try String(contentsOf: other.configuration, encoding: .utf8).contains("\"origin\""))
        _ = try other.start(["run"])
        try await eventually("both have everything") {
            let (here, there) = (try await source.nodes(), try await target.nodes())
            return try await source.syncState().repair == nil && here == there && here.contains(node)
        }
        let again = try await other.run(words + ["--yes"])
        #expect(again.status == 1)
        #expect(again.text.contains("(already-that-graph)"))
    }

    /// Another device has sent a file that this one never fetched. The look brings it along.
    @Test func mergesASyncedGraph() async throws {
        let (first, second, hash) = try await twoDevices()
        let source = try first.open()
        let target = try LogStore.create(at: first.root.appending(path: "t"), options: .test)
        let node = try await addNode(target)
        #expect(try await first.run(["add", "t"] + first.remote(prefix: "q")).status == 0)
        try await eventually("the target is sent") { try await target.unsentChanges().count == 0 }

        let old = try await source.syncState()
        let id = try await target.graphID()
        let words = ["join", "--merge", "g", id.hex] + first.remote(prefix: "q")
        let question = try await first.ask(words)
        let text = try question.text()
        for part in [
            "Looking whether the old bucket has something",
            "This device has everything that is in ", "the graph's other devices (",
            "syncs with \(first.bucket.absoluteString) bucket b prefix p. The merge makes it a new",
            "graph \(id.hex), which syncs with \(first.bucket.absoluteString) bucket b prefix q",
        ] { #expect(text.contains(part), "\(text)") }
        #expect(source.blobs.contains(hash))
        let merged = try await question.answer("yes")
        #expect(merged.status == 0, "\(merged.text)")
        #expect(merged.text.contains("Run \"ge sync repair\" on every other device too"))
        #expect(try await source.syncState().device != old.device)
        try await eventually("the target has the source's nodes") {
            let (here, there) = (try await source.nodes(), try await target.nodes())
            return here == there && here.contains(node)
        }
        try await target.want(hash)
        try await eventually("the file came along") { target.blobs.contains(hash) }
        // The other device syncs the old graph as before.
        #expect(try await second.open().graphID() == old.graph)
        #expect(!(try String(contentsOf: first.configuration, encoding: .utf8)).contains("recoveries"))
    }

    @Test func movesAndGoesBack() async throws {
        let (first, second, hash) = try await twoDevices()
        let one = try first.open(), two = try second.open()
        let new = first.remote(prefix: "new")
        let refused = try await first.run(["repair", "g"] + new)
        #expect(refused.status == 1)
        #expect(refused.text.contains("(needs-confirmation)"))
        #expect(try await first.ask(["repair", "g"] + new).answer("").status == 1)
        #expect(try await one.syncState().remote?.prefix == "p")

        // While the user thinks, the other device sends an edit, which comes along.
        let question = try await first.ask(["repair", "g"] + new)
        #expect(try question.text().contains("The move makes it sync with "))
        let late = try await addNode(two)
        try await eventually("the edit arrives") { try await one.nodes().contains(late) }
        let moved = try await question.answer("y")
        #expect(moved.status == 0, "\(moved.text)")
        #expect(moved.text.contains("Move the graph on its other devices too"))
        #expect(!moved.text.contains("(look-again)"))
        #expect(try await one.syncState().remote?.prefix == "new")

        // The other one follows, and both sync there.
        let followed = try await second.run(["repair", "g", "--yes"] + new)
        #expect(followed.status == 0, "\(followed.text)")
        let node = try await addNode(two)
        try await eventually("they sync in the new bucket") { try await one.nodes().contains(node) }
        #expect(one.blobs.contains(hash))

        // And back.
        let back = try await first.run(["repair", "g", "--yes"] + first.remote)
        #expect(back.status == 0, "\(back.text)")
        #expect(try await one.syncState().remote?.prefix == "p")
        try await eventually("everything is sent") { try await one.unsentChanges().count == 0 }

        #expect(try await first.run(["pause", "g"]).status == 0)
        let paused = try await first.run(["repair", "g", "--yes"] + new)
        #expect(paused.status == 1)
        #expect(paused.text.contains("(graph-paused)"))
    }

    /// An edit with a file that isn't here arrives between the question and the step.
    @Test func looksAgain() async throws {
        let (first, second, _) = try await twoDevices()
        let one = try first.open(), two = try second.open()
        let question = try await first.ask(["repair", "g"] + first.remote(prefix: "new"))
        let file = try two.content(Data(repeating: 9, count: 60_000))
        let hash = try #require(file.hash)
        let node = try await addNode(two, file)
        try await eventually("the edit arrives") { try await one.nodes().contains(node) }
        #expect(!one.blobs.contains(hash))
        try question.type("y")
        try await question.appears(2)
        #expect(try question.text().contains("(look-again)"))
        #expect(one.blobs.contains(hash))
        #expect(try await one.syncState().remote?.prefix == "p")
        let moved = try await question.answer("y")
        #expect(moved.status == 0, "\(moved.text)")
        #expect(try await one.syncState().remote?.prefix == "new")
    }

    /// The service ends in the middle of the look, and later in the repair.
    @Test func serviceEndsDuringAMove() async throws {
        let (device, store, service) = try await syncing()
        try await suspend(service, syncing: store)
        let words = ["repair", "g"] + device.remote(prefix: "new")
        let (command, log) = try device.start(words + ["--yes"])
        try await eventually("it looks") {
            try String(contentsOf: log, encoding: .utf8).contains("Reading what the bucket holds")
        }
        kill(service.processIdentifier, SIGKILL)
        try await end(of: command)
        // It couldn't look, says so, and the user has agreed.
        let text = try String(contentsOf: log, encoding: .utf8)
        #expect(command.terminationStatus == 0, "\(text)")
        #expect(text.contains("(old-bucket-unread)"))
        #expect(text.contains("(sync-service-not-running)"))
        let next = try device.start(["run"])
        try await eventually("the engine begins") { try await store.syncState().remote?.prefix == "new" }
        kill(next.process.processIdentifier, SIGKILL)
        try await end(of: next.process)
        _ = try device.start(["run"])
        try await eventually("the repair ends") { try await store.syncState().repair == nil }
        #expect(try await store.unsentChanges().count == 0)
    }

    /// Interrupted or killed at the look, at the question, and at the wait for the service.
    @Test func recoveriesThatStop() async throws {
        let (device, store, service) = try await syncing()
        let words = ["repair", "g"] + device.remote(prefix: "new")
        func configured() throws -> String { try String(contentsOf: device.configuration, encoding: .utf8) }
        let before = try configured()

        try await suspend(service, syncing: store)
        let (looking, log) = try device.start(words + ["--yes"])
        try await eventually("it looks") {
            try String(contentsOf: log, encoding: .utf8).contains("Reading what the bucket holds")
        }
        looking.interrupt()
        try await end(of: looking)
        #expect(looking.terminationStatus == 130)
        #expect(try String(contentsOf: log, encoding: .utf8).contains("Nothing was changed"))
        #expect(try configured() == before)
        kill(service.processIdentifier, SIGCONT)

        let asked = try await device.ask(words)
        asked.process.interrupt()
        try await end(of: asked.process)
        #expect(asked.process.terminationReason == .uncaughtSignal)
        #expect(try configured() == before)

        // The service doesn't let go. An interruption removes the mark.
        let waiting = try await device.ask(words)
        try await suspend(service, syncing: store)
        try waiting.type("y")
        try await eventually("it waits") { try waiting.text().contains("Waiting until no other program") }
        #expect(try configured().contains("\"kind\" : \"move\""))
        waiting.process.interrupt()
        try await end(of: waiting.process)
        #expect(waiting.process.terminationStatus == 130)
        #expect(try waiting.text().contains("Nothing was changed"))
        #expect(try configured() == before)
        kill(service.processIdentifier, SIGCONT)
        try await eventually("it syncs") { try EngineLock.isHeld(graph: store.directory) }

        // Killed there, its mark stays, and resume ends that.
        let killed = try await device.ask(words)
        try await suspend(service, syncing: store)
        try killed.type("y")
        try await eventually("it waits") { try killed.text().contains("Waiting until no other program") }
        kill(killed.process.processIdentifier, SIGKILL)
        try await end(of: killed.process)
        kill(service.processIdentifier, SIGCONT)
        #expect(try configured().contains("\"kind\" : \"move\""))
        #expect(try await device.run(["resume", "g"]).status == 0)
        #expect(try configured() == before)
        try await eventually("it syncs") { try EngineLock.isHeld(graph: store.directory) }
        #expect(try await store.syncState().remote?.prefix == "p")
        let moved = try await device.run(words + ["--yes"])
        #expect(moved.status == 0, "\(moved.text)")
        #expect(try await store.syncState().remote?.prefix == "new")
    }

    // MARK: The service and commands that meet

    /// The user moves the graph's directory away and joins again.
    @Test func directoryIsReplaced() async throws {
        let (device, old, _) = try await syncing()
        let id = try await old.graphID().hex
        let moved = device.root.appending(path: "g-old")
        try FileManager.default.moveItem(at: old.directory, to: moved)
        let join = try await device.run(["join", "g", id] + device.remote)
        #expect(join.status == 0, "\(join.text)")
        #expect(join.text.contains("is complete"), "\(join.text)")
        try await eventually("the old one is let go", posting: false) {
            try !EngineLock.isHeld(graph: moved)
        }
        let new = try device.open()
        try await addNode(new)
        try await eventually("the new one syncs", posting: false) {
            try await new.unsentChanges().count == 0
        }
    }

    /// pause and resume are killed as soon as they have written the configuration.
    @Test func killedBeforeItTellsTheService() async throws {
        let (device, store, _) = try await syncing()
        func isPaused() throws -> Bool {
            try String(contentsOf: device.configuration, encoding: .utf8).contains("pausedSince")
        }
        for _ in 0..<5 {
            for (command, pauses) in [("pause", true), ("resume", false)] {
                let process = try device.start([command, "g"]).process
                while process.isRunning, try isPaused() != pauses { usleep(200) }
                kill(process.processIdentifier, SIGKILL)
                try await end(of: process)
                try #require(try isPaused() == pauses)
                try await eventually("the engine follows", posting: false) {
                    try EngineLock.isHeld(graph: store.directory) != pauses
                }
            }
        }
    }

    /// A rebuild ends only its own mark. A pause meanwhile stays, and another rebuild waits.
    @Test func pauseDuringARebuild() async throws {
        let (device, store, _) = try await syncing(nodes: 3_000)
        for second in ["pause", "rebuild"] {
            let (rebuild, log) = try device.start(["rebuild", "g"])
            try await eventually("it rebuilds", posting: false) {
                try String(contentsOf: log, encoding: .utf8).contains("Rebuilding") || !rebuild.isRunning
            }
            let other = try await device.run([second, "g"])
            #expect(other.status == 0, "\(other.text)")
            try await end(of: rebuild)
            #expect(rebuild.terminationStatus == 0)
            let configuration = try String(contentsOf: device.configuration, encoding: .utf8)
            #expect(configuration.contains("pausedSince") == (second == "pause"))
            #expect(!configuration.contains("recoveries"))
            if second == "pause" {
                #expect(try !EngineLock.isHeld(graph: store.directory))
                try await addNode(store)
                #expect(try await device.run(["status", "g"]).text.contains("engine: not running"))
                #expect(try await store.unsentChanges().count == 1)
                #expect(try await device.run(["resume", "g"]).status == 0)
            }
            try await eventually("it syncs", posting: false) {
                try EngineLock.isHeld(graph: store.directory)
            }
        }
    }

    /// A symbolic link, and other capitals on a volume that ignores them.
    @Test func severalNames() async throws {
        let (device, store, _) = try await syncing()
        let files = FileManager.default
        try files.createSymbolicLink(
            at: device.root.appending(path: "link"), withDestinationURL: store.directory)
        var names = ["link"]
        if files.fileExists(atPath: device.root.appending(path: "G").path) { names.append("G") }
        for name in names {
            #expect(try await device.run(["add", name]).status == 0)
            let text = try String(contentsOf: device.configuration, encoding: .utf8)
            #expect(text.components(separatedBy: "\"directory\"").count == 2)
            #expect(try await device.run(["pause", name]).status == 0)
            #expect(try !EngineLock.isHeld(graph: store.directory))
            try await addNode(store)
            #expect(try await device.run(["status", "g"]).text.contains("paused since"))
            #expect(try await store.unsentChanges().count == 1)
            #expect(try await device.run(["resume", name]).status == 0)
            try await eventually("it syncs", posting: false) {
                try await store.unsentChanges().count == 0
            }
        }
    }

    /// SIGTERM while the engine sends its last changes because of a pause.
    @Test func stoppedDuringAPause() async throws {
        let (device, store, service) = try await syncing()
        for i in 0..<100 {
            let content = Data((0..<40_000).map { UInt8(truncatingIfNeeded: $0 &* (i + 1)) })
            try await addNode(store, try store.content(content))
        }
        let pause = try device.start(["pause", "g"]).process
        try await eventually("the entry is paused", posting: false) {
            try String(contentsOf: device.configuration, encoding: .utf8).contains("pausedSince")
        }
        service.terminate()
        try await end(of: service)
        try await end(of: pause)
        #expect((service.terminationStatus, pause.terminationStatus) == (0, 0))
        #expect(try await store.unsentChanges().count == 0)
    }

    /// Two programs add a graph with different buckets. The second one says what is so.
    @Test func addedTwiceAtOnce() async throws {
        for _ in 0..<6 {
            let device = try Device()
            let store = try await device.create()
            let adds = try ["one", "two"].map {
                try device.start(["add", "g"] + device.remote(prefix: $0))
            }
            for add in adds { try await end(of: add.process) }
            #expect(adds.allSatisfy { $0.process.terminationStatus == 0 })
            let texts = try adds.map { try String(contentsOf: $0.log, encoding: .utf8) }
            #expect(texts.count { $0.contains("(remote-changed)") } == 1, "\(texts)")
            // The first one switched the graph, and the entry is the second one's.
            let last = try #require(texts.firstIndex { $0.contains("(remote-changed)") })
            #expect(try await store.syncState().remote?.prefix == ["one", "two"][1 - last])
            let configuration = try String(contentsOf: device.configuration, encoding: .utf8)
            #expect(configuration.contains("\"prefix\" : \"\(["one", "two"][last])\""))
        }
    }

    /// Its terminal is closed, or nobody reads its output any more, while it waits.
    @Test func closedTerminalOrPipe() async throws {
        let (device, store, service) = try await syncing()
        let before = try String(contentsOf: device.configuration, encoding: .utf8)
        try await suspend(service, syncing: store)
        let (hungUp, log) = try device.start(["rebuild", "g"])
        try await eventually("it waits", posting: false) {
            try String(contentsOf: log, encoding: .utf8).contains("Waiting until no other program")
        }
        kill(hungUp.processIdentifier, SIGHUP)
        try await end(of: hungUp)
        #expect(hungUp.terminationStatus == 130)
        #expect(try String(contentsOf: device.configuration, encoding: .utf8) == before)

        let pipe = Pipe()
        try pipe.fileHandleForReading.close()
        let unread = try device.start(["rebuild", "g"], output: pipe.fileHandleForWriting).process
        try await end(of: unread)
        #expect(try String(contentsOf: device.configuration, encoding: .utf8) == before)
        kill(service.processIdentifier, SIGCONT)
        try await eventually("it syncs") { try EngineLock.isHeld(graph: store.directory) }
    }

    /// Two devices with a running service each, and a file of the second one that the first
    /// one hasn't fetched.
    private func twoDevices() async throws -> (Device, Device, ContentHash) {
        let (first, one, _) = try await syncing()
        let second = try Device(sharing: first)
        let id = try await one.graphID().hex
        _ = try second.start(["run"])
        #expect(try await second.run(["join", "g", id] + first.remote).status == 0)
        let two = try second.open()
        let file = try two.content(Data(repeating: 5, count: 70_000))
        let hash = try #require(file.hash)
        let node = try await addNode(two, file)
        try await eventually("the edit arrives") { try await one.nodes().contains(node) }
        #expect(!one.blobs.contains(hash))
        return (first, second, hash)
    }

    // MARK: Retiring and rejoining

    @Test func retireAndRejoin() async throws {
        let (first, second, _) = try await twoDevices()
        let one = try first.open(), two = try second.open()
        let old = try await two.deviceID()
        try await eventually("the first knows the second") {
            try await one.devices().contains { $0.device == old }
        }
        let words = ["retire", "g", String(old.hex.prefix(6))]
        let unasked = try await first.run(words)
        #expect(unasked.status == 1)
        #expect(unasked.text.contains("(needs-confirmation)"))
        let retired = try await first.ask(words).answer("y")
        #expect(retired.status == 0, "\(retired.text)")
        #expect(retired.text.contains("is retired. It stops syncing when it next connects"))
        try await eventually("the second knows") { try await two.syncState().isRetired }

        // It keeps what is written there, and sends it as a new device.
        let node = try await addNode(two)
        let rejoined = try await second.run(["rejoin", "g"])
        #expect(rejoined.status == 0, "\(rejoined.text)")
        #expect(try await two.deviceID() != old)
        try await eventually("the change arrives") { try await one.nodes().contains(node) }

        // The same for the device itself.
        let last = try await addNode(two)
        let new = try await two.deviceID()
        let own = try await second.run(["retire", "g"])
        #expect(own.status == 0, "\(own.text)")
        #expect(own.text.contains("Everything was sent to "))
        #expect(try await second.run(["status", "g"]).text.contains("ge sync rejoin"))
        try await eventually("the first knows it") {
            let hasNode = try await one.nodes().contains(last)
            let progress = try await one.retirement(of: new)
            return hasNode && progress?.isRetired == true
        }
        #expect(try await second.run(["rejoin", "g"]).status == 0)
    }

    /// Programs that change the configuration at once lose nothing.
    @Test func configurationChangedAtOnce() async throws {
        let device = try Device()
        var processes: [Process] = []
        for i in 0..<12 {
            _ = try LogStore.create(at: device.root.appending(path: "g\(i)"), options: .test)
        }
        for i in 0..<12 {
            processes.append(try device.start(["add", "g\(i)"] + device.remote).process)
        }
        for process in processes {
            try await end(of: process)
            #expect(process.terminationStatus == 0)
        }
        let text = try String(contentsOf: device.configuration, encoding: .utf8)
        #expect(text.components(separatedBy: "\"directory\"").count == 13)
        // Neither do their keys.
        let keys = try JSONSerialization.jsonObject(with: Data(contentsOf: device.keys))
        #expect((keys as? [String: Any])?.count == 12)
    }

    @Test func badArgumentsAndFiles() async throws {
        let device = try Device()
        let usage = try await device.run(["frobnicate"])
        #expect(usage.status == 64)
        #expect(usage.text.hasPrefix("graph-syncd-for-tests: Unknown command frobnicate"))
        #expect(try await device.run(["help"]).status == 0)
        #expect(try await device.run(["status"]).text.contains("No graphs are configured"))
        #expect(try await device.run(["repair", "g"]).status == 1)

        let bucket = device.bucket.appending(path: "b")
        try FileManager.default.createDirectory(at: bucket, withIntermediateDirectories: true)
        try Data().write(to: bucket.appending(path: ".lock"))
        let set = try await device.run(
            ["set-credentials", "--access-key-id", "AK"] + device.remote.prefix(4),
            input: "s3cr3t\n")
        #expect(set.status == 0, "\(set.text)")
        #expect(set.text == "Stored the credentials AK for bucket b in "
            + "\(device.root.appending(path: "credentials.json").path)\n")

        let service = try device.start(["run"])
        try await eventually("it says that nothing is there") {
            try String(contentsOf: service.log, encoding: .utf8).contains("No graphs are configured")
        }
        try FileManager.default.createDirectory(
            at: device.configuration.deletingLastPathComponent(), withIntermediateDirectories: true)
        try Data("[".utf8).write(to: device.configuration)
        let status = try await device.run(["status"])
        #expect(status.status == 1)
        #expect(status.text.contains("(unusable-file)"))
        try await eventually("the service says so") {
            try String(contentsOf: service.log, encoding: .utf8).contains("(unusable-file)")
        }
        #expect(service.process.isRunning)
        service.process.terminate()
        try await end(of: service.process)
        #expect(service.process.terminationStatus == 0)
    }

    // MARK: Whole procedures

    /// Two devices that are used with `ge` only. Nothing in the bucket is in the clear.
    @Test(needsGe) func usedWithGe() async throws {
        let first = try Device(), second = try Device(sharing: first)
        func ge(_ device: Device, _ arguments: [String]) async throws -> String {
            let (status, text) = try await device.ge(arguments)
            #expect(status == 0, "\(arguments): \(text)")
            return text
        }
        let long = String(repeating: "wordInALongText ", count: 5_000)
        _ = try await ge(
            first, ["--new", "--sqlite", "g", "-e", "text labelOfAShortText wordInAShortText"])
        _ = try await ge(first, ["g", "-e", "text labelOfALongText \(long)"])
        _ = try await ge(first, ["sync", "add", "g"] + first.remote)
        _ = try first.start(["run"])
        let one = try first.open()
        try await eventually("everything is sent") { try await one.unsentChanges().count == 0 }

        _ = try second.start(["run"])
        let id = try await one.graphID().hex
        let joined = try await ge(second, ["sync", "join", "g", id] + first.remote)
        #expect(joined.contains("is complete"))
        let two = try second.open()
        #expect(try await ge(second, ["g", "-e", "at labelOfAShortText cat"]) == "wordInAShortText")
        // The file comes when `ge` needs it.
        #expect(files(of: one).count == 1 && files(of: two).isEmpty)
        #expect(
            try await ge(second, ["g", "-e", "at labelOfALongText cat"])
                .contains("wordInALongText word"))
        #expect(files(of: two) == files(of: one))

        // Both edit one text at once, which is a conflict on both, and one of them settles it.
        for device in [first, second] {
            #expect(try await device.run(["pause", "g"]).status == 0)
        }
        for (device, text) in [(first, "one"), (second, "two")] {
            _ = try await ge(device, ["g", "-e", "text \(text) \(text)"])
            _ = try await ge(device, ["g", "-e", "at labelOfAShortText {sd @000000000000/\(text)}"])
        }
        for device in [first, second] {
            #expect(try await device.run(["resume", "g"]).status == 0)
        }
        for device in [first, second] {
            try await eventually("the conflict is there") {
                try await device.ge(["g", "-e", "at labelOfAShortText cat"]).text.contains("conflict")
            }
        }
        _ = try await ge(second, ["g", "-e", "at labelOfAShortText {sd @000000000000/two}"])
        try await eventually("it is settled") {
            try await device(first, shows: "two", at: "labelOfAShortText")
        }
        #expect(try await one.nodes() == two.nodes())
        try await expectNothingInTheClear(
            in: first.bucket, ["labelOf", "wordIn"], of: [one, two])
    }

    private func device(_ device: Device, shows text: String, at label: String) async throws -> Bool {
        try await device.ge(["g", "-e", "at \(label) cat"]).text == text
    }

    /// The hashes of the files that are there.
    private func files(of store: LogStore) -> Set<String> {
        let names = FileManager.default.enumerator(atPath: store.blobs.root.path)
        return Set((names?.allObjects as? [String] ?? []).map { ($0 as NSString).lastPathComponent }
            .filter { $0.count == 64 })
    }

    /// Neither the words, nor ids of nodes, names of devices or hashes of files,
    /// in the names or in the contents of the objects.
    private func expectNothingInTheClear(
        in bucket: URL, _ words: [String], of stores: [LogStore]
    ) async throws {
        var secrets = words.map { Data($0.utf8) }
        for store in stores {
            for node in try await store.nodes() where node != .origin {
                secrets.append(Data(node.description.utf8))
            }
            for device in try await store.devices() where !device.name.isEmpty {
                secrets.append(Data(device.name.utf8))
            }
            for hash in files(of: store) {
                secrets += [Data(hash.utf8), try #require(ContentHash(hex: hash)).bytes]
            }
        }
        let names = try objects(in: bucket)
        for name in names {
            let content = try Data(contentsOf: bucket.appending(path: "b").appending(path: name))
            for secret in secrets {
                #expect(content.range(of: secret) == nil)
                #expect(Data(name.utf8).range(of: secret) == nil)
            }
        }
        #expect(names.count > 5 && secrets.count > 20)
    }

    /// The names of the files that hold the objects, where `%2F` stands for a slash.
    private func objects(
        in root: URL, _ bucket: String = "b", of graph: String? = nil
    ) throws -> [String] {
        try FileManager.default.contentsOfDirectory(atPath: root.appending(path: bucket).path)
            .filter { !$0.hasPrefix(".") && (graph.map($0.contains) ?? true) }
    }

    /// A backup by `ge` is put in the place of the graph, and added again as `ge` says. The
    /// graph in its old place has an edit that wasn't sent.
    @Test(needsGe) func backupIsPutBack() async throws {
        let (first, second, hash) = try await twoDevices()
        let one = try first.open(), two = try second.open()
        try await one.want(hash)
        try await eventually("the file is here") { one.blobs.contains(hash) }
        let backup = try await first.ge(["backup", "g", "copy"])
        #expect(backup.status == 0, "\(backup.text)")
        #expect(backup.text.contains("ge sync add"), "\(backup.text)")

        let sent = try await addNode(one)
        try await eventually("an edit after the backup") { try await two.nodes().contains(sent) }
        #expect(try await first.run(["pause", "g"]).status == 0)
        let unsent = try await addNode(one)
        let old = first.root.appending(path: "old")
        try FileManager.default.moveItem(at: one.directory, to: old)
        try FileManager.default.moveItem(at: first.root.appending(path: "copy"), to: one.directory)
        #expect(try await first.run(["resume", "g"]).status == 0)
        let restored = try first.open()
        let before = try await restored.syncState()
        for name in ["g", "old"] {
            // As ge backup prints it.
            let add = try await first.ge(["sync", "add", name])
            #expect(add.status == 0, "\(add.text)")
            #expect(!add.text.contains("Switched"))
        }
        #expect(try await restored.syncState().device == before.device)
        for store in [restored, two] {
            try await eventually("everything is everywhere") {
                let nodes = try await store.nodes()
                return nodes.contains(sent) && nodes.contains(unsent)
            }
        }
        #expect(restored.blobs.contains(hash))
        #expect(try await restored.notices().isEmpty)
    }

    /// No device is left, and the bucket has lost some objects, or all of them. A repair of the
    /// backup brings back what it holds.
    @Test(needsGe, arguments: [true, false]) func backupRepairsTheBucket(losesAll: Bool) async throws {
        let (first, second, hash) = try await twoDevices()
        let one = try first.open()
        try await one.want(hash)
        try await eventually("the file is here") { one.blobs.contains(hash) }
        let nodes = try await one.nodes(), id = try await one.graphID().hex
        #expect(try await first.ge(["backup", "g", "copy"]).status == 0)
        for device in [first, second] {
            #expect(try await device.run(["pause", "g"]).status == 0)
            try FileManager.default.removeItem(at: device.root.appending(path: "g"))
        }
        // All segments and files, or with them the directory and the statuses too.
        let lost = try objects(in: first.bucket, of: id)
            .filter { losesAll || !$0.contains("devices") }
        #expect(lost.count >= 3)
        for name in lost {
            try FileManager.default.removeItem(
                at: first.bucket.appending(path: "b").appending(path: name))
        }

        let new = try Device(sharing: first)
        try FileManager.default.moveItem(
            at: first.root.appending(path: "copy"), to: new.root.appending(path: "g"))
        #expect(try await new.ge(["sync", "add", "g"] + first.remote).status == 0)
        _ = try new.start(["run"])
        let repair = try await new.ge(["sync", "repair", "g"])
        #expect(repair.status == 0, "\(repair.text)")

        let last = try Device(sharing: first)
        _ = try last.start(["run"])
        let join = try await last.ge(["sync", "join", "g", id] + first.remote)
        #expect(join.status == 0, "\(join.text)")
        let store = try last.open()
        #expect(try await store.nodes() == nodes)
        try await store.want(hash)
        try await eventually("the file is there again") { store.blobs.contains(hash) }
        #expect(try await store.notices().isEmpty)
    }

    /// The reader in formalization/reader, which knows only the specification, finds the same in
    /// a bucket as the devices: after a conflict, a retirement and a move to another bucket.
    @Test func bucketIsReadWithoutOurPrograms() async throws {
        let (first, second, _) = try await twoDevices(), third = try Device(sharing: first)
        let one = try first.open(), two = try second.open()
        let id = try await one.graphID().hex
        _ = try third.start(["run"])
        #expect(try await third.run(["join", "g", id] + first.remote).status == 0)
        let three = try third.open(), retired = try await three.deviceID()

        // The device that is retired writes a node that the others then edit at once.
        let contents = (1...4).map { Data(repeating: $0, count: 50_000) } + [Data("short".utf8)]
        let files = try contents.map(three.content)
        let (node, deleted) = try await three.edit {
            let nodes = (try $0.createNode(), try $0.createNode())
            for (node, file) in [(nodes.0, files[0]), (nodes.1, files[4])] {
                try $0.setData(file, of: node)
                try $0.insertEdge(from: .origin, .text("a\tlabel"), to: node)
            }
            return nodes
        }
        for store in [one, two] {
            try await eventually("the edits arrive") {
                try await store.nodes().isSuperset(of: [node, deleted])
            }
        }
        try await eventually("the first knows the third") {
            try await one.devices().contains { $0.device == retired }
        }
        let retire = try await first.run(["retire", "g", retired.hex, "--yes"])
        #expect(retire.status == 0, "\(retire.text)")
        for device in [first, second] {
            #expect(try await device.run(["pause", "g"]).status == 0)
        }
        for (store, content) in [(one, contents[1]), (two, contents[2])] {
            let file = try store.content(content)
            try await store.edit { try $0.setData(file, of: node) }
        }
        for device in [first, second] {
            #expect(try await device.run(["resume", "g"]).status == 0)
        }
        for store in [one, two] {
            try await eventually("the conflict is there") {
                try await store.dataVersions(of: node).count == 2
            }
        }
        let new = ["--endpoint", first.bucket.absoluteString, "--bucket", "new", "--prefix", "a/b"]
        for device in [first, second] {
            let move = try await device.run(["repair", "g", "--yes"] + new)
            #expect(move.status == 0, "\(move.text)")
        }
        try await two.write { try $0.deleteNode(deleted) }
        let last = try two.content(contents[3]), added = try await addNode(two, last)
        try await eventually("they sync in the new bucket") {
            let (here, there) = (try await one.nodes(), try await two.nodes())
            return here == there && here.contains(added) && !here.contains(deleted)
        }
        for device in [first, second] {
            #expect(try await device.run(["pause", "g"]).status == 0)
        }

        let found = try await read(bucket: "new", of: first, graph: id)
        #expect(found.status == 1)
        #expect(
            found.text.contains("Problems: 1\n- The data of \(node) is in conflict."),
            "\(found.text)")
        // The other id is that of the first device from before its graph was synced.
        #expect(found.text.contains("2 device ids that wrote changes have no name here."))
        #expect(Set(found.nodes.keys) == Set(try await one.nodes().map(\.description)))
        #expect(found.edges == Set(try await one.edges().map {
            [$0.source, $0.label, $0.sink].map(\.description)
        }))
        #expect(found.labels.contains("a\\tlabel"))
        for node in try await one.nodes() {
            let read = try #require(found.nodes[node.description])
            let times = try await one.times(of: node)
            let versions = try await one.dataVersions(of: node)
            #expect(read.created.flatMap(wall) == times.created?.wall)
            #expect(read.modified.flatMap(wall) == times.modified?.wall)
            #expect(read.data.map(\.sha256) == versions.map { $0.content.hash?.hex })
            #expect(read.data.map(\.device) == versions.map(\.device.hex))
            #expect(read.data.map { wall($0.written) } == versions.map(\.timestamp.wall))
        }
        #expect(found.nodes[node.description]?.earlier.map(\.sha256) == [files[0].hash?.hex])
        #expect(found.deleted[deleted.description]?.earlier.map(\.text) == ["short"])
        #expect(Set(contents).isSubset(of: found.files.values))
        for (name, content) in found.files { #expect(ContentHash(of: content).hex == name) }

        // Only the old bucket has the name of the retired device.
        #expect(try objects(in: first.bucket, "new").allSatisfy {
            !$0.hasSuffix("devices%2Fv1%2F\(retired.hex)")
        })
        #expect(found.devices[retired.hex]?.name == nil)
        let old = try await read(bucket: "b", of: first, graph: id)
        #expect(old.text.contains("Problems: 1\n"), "\(old.text)")
        #expect(old.devices[retired.hex]?.name?.isEmpty == false)
        #expect(old.devices[retired.hex]?.retired != nil)
    }

    /// What the reader writes, as its instructions in cli/docs/sqlite-graphs.md say.
    private struct ReadBucket {
        struct Version: Decodable {
            let written: String, device: String, sha256: String?, text: String?
        }
        struct Node: Decodable { let created: String?, modified: String?, data, earlier: [Version] }
        struct Device: Decodable { let name: String?, retired: String? }
        let status: Int32, text: String
        let nodes: [String: Node], deleted: [String: Node], devices: [String: Device]
        let edges: Set<[String]>, labels: Set<String>
        /// By their names
        let files: [String: Data]
    }

    private func wall(_ date: String) -> Int64? {
        let style = Date.ISO8601FormatStyle(includingFractionalSeconds: true)
        return (try? Date(date, strategy: style)).map {
            Int64(($0.timeIntervalSince1970 * 1000).rounded())
        }
    }

    /// Copies the bucket as a provider's tool does, and runs the reader on the copy.
    private func read(bucket: String, of device: Device, graph: String) async throws -> ReadBucket {
        let root = try newDirectory()
        for name in try objects(in: device.bucket, bucket) {
            let copy = root.appending(path: "copy/" + name.replacing("%2F", with: "/"))
            try FileManager.default.createDirectory(
                at: copy.deletingLastPathComponent(), withIntermediateDirectories: true)
            try FileManager.default.copyItem(
                at: device.bucket.appending(path: bucket).appending(path: name), to: copy)
        }
        let keys = try JSONDecoder().decode(
            [String: [String: Data]].self, from: Data(contentsOf: device.keys))
        let key = try #require(keys[graph]?.values.first.flatMap { GraphKey(bytes: $0) })

        var repository = URL(filePath: #filePath)
        for _ in 0..<5 { repository.deleteLastPathComponent() }
        let log = root.appending(path: "log"), out = root.appending(path: "out"), code = Pipe()
        FileManager.default.createFile(atPath: log.path, contents: nil)
        let process = Process(), output = try FileHandle(forWritingTo: log)
        process.executableURL = URL(filePath: "/usr/bin/env")
        process.arguments = [
            "python3", "-B", repository.appending(path: "formalization/reader/read_bucket.py").path,
            root.appending(path: "copy").path, out.path,
        ]
        process.standardInput = code
        (process.standardOutput, process.standardError) = (output, output)
        try process.run()
        try code.fileHandleForWriting.write(contentsOf: Data((key.code + "\n").utf8))
        try code.fileHandleForWriting.close()
        try await end(of: process)
        let text = try String(contentsOf: log, encoding: .utf8)
        try #require(process.terminationStatus != 127, "This test needs python3: \(text)")
        try #require(FileManager.default.fileExists(atPath: out.path), "\(text)")

        func json<T: Decodable>(_ name: String) throws -> T {
            try JSONDecoder().decode(T.self, from: Data(contentsOf: out.appending(path: name)))
        }
        let edges = try String(contentsOf: out.appending(path: "edges.tsv"), encoding: .utf8)
            .split(separator: "\n").dropFirst()
            .map { $0.split(separator: "\t", omittingEmptySubsequences: false).map(String.init) }
        let data = out.appending(path: "data")
        let files = try FileManager.default.contentsOfDirectory(atPath: data.path)
            .map { ($0, try Data(contentsOf: data.appending(path: $0))) }
        return ReadBucket(
            status: process.terminationStatus, text: text, nodes: try json("nodes.json"),
            deleted: try json("deleted-nodes.json"), devices: try json("devices.json"),
            edges: Set(edges.map { Array($0.prefix(3)) }), labels: Set(edges.map { $0[3] }),
            files: Dictionary(uniqueKeysWithValues: files))
    }

    /// The key reaches a device late, and nothing tells its service.
    @Test func keyComesLater() async throws {
        let (first, one, _) = try await syncing()
        let second = try Device(sharing: first, sharesKeys: false)
        try FileManager.default.copyItem(at: first.keys, to: second.keys)
        let service = try second.start(["run"]).process
        let id = try await one.graphID().hex
        #expect(try await second.run(["join", "g", id] + first.remote).status == 0)
        service.terminate()
        try await end(of: service)

        let away = second.root.appending(path: "away.json")
        try FileManager.default.moveItem(at: second.keys, to: away)
        _ = try second.start(["run"])
        let node = try await addNode(one), two = try second.open()
        let own = try await addNode(two)
        try await eventually("it says so", posting: false) {
            try await second.run(["status", "g"], posting: false).text.contains("(key-needed)")
        }
        #expect(try await !two.nodes().contains(node))
        #expect(try await two.unsentChanges().count == 1)
        try FileManager.default.moveItem(at: away, to: second.keys)
        // It looks again after 30 seconds, also if another test run has woken it, and then at
        // least every 5 minutes.
        try await eventually("it finds the key", within: .seconds(330), posting: false) {
            try await two.nodes().contains(node)
        }
        try await eventually("the other gets its edit") { try await one.nodes().contains(own) }
        #expect(try await !second.run(["status", "g"]).text.contains("(key-needed)"))
    }

    /// Copies of a local graph are added to one place, on devices with the same key or with one
    /// each, and neither `add` finds anything there, since no service has sent anything yet. The
    /// services then begin at once. One goes on, and the other stops and is merged.
    @Test(arguments: [true, false]) func copiesAddedAtOnce(sharesKeys: Bool) async throws {
        let first = try Device(), second = try Device(sharing: first, sharesKeys: sharesKeys)
        let devices = [first, second]
        _ = try await first.create()
        try FileManager.default.copyItem(
            at: first.root.appending(path: "g"), to: second.root.appending(path: "g"))
        let stores = try devices.map { try $0.open() }
        let nodes = [try await addNode(stores[0]), try await addNode(stores[1])]
        let adds = try devices.map { try $0.start(["add", "g"] + $0.remote).process }
        for add in adds { try await end(of: add) }
        #expect(adds.allSatisfy { $0.terminationStatus == 0 })
        let services = try devices.map { try $0.start(["run"]).process }

        func refused() async throws -> [Int] {
            var found: [Int] = []
            for i in 0...1 where try await devices[i].run(["status", "g"]).text
                .contains("(graph-already-exists)") { found.append(i) }
            return found
        }
        try await eventually("one is refused") { try await refused().count == 1 }
        let loser = try await refused()[0], winner = 1 - loser
        // It stays so after a restart.
        services[loser].terminate()
        try await end(of: services[loser])
        _ = try devices[loser].start(["run"])
        try await eventually("the other one sends") {
            try await stores[winner].unsentChanges().count == 0
        }
        #expect(try await refused() == [loser])
        #expect(try await !stores[winner].nodes().contains(nodes[loser]))

        if !sharesKeys {
            // iCloud Keychain brings the key.
            var keys = try JSONSerialization.jsonObject(
                with: Data(contentsOf: devices[winner].keys)) as! [String: [String: String]]
            let own = try JSONSerialization.jsonObject(
                with: Data(contentsOf: devices[loser].keys)) as! [String: [String: String]]
            for (graph, items) in own { keys[graph, default: [:]].merge(items) { $1 } }
            #expect(keys.values.first?.count == 2)
            try JSONSerialization.data(withJSONObject: keys)
                .write(to: devices[loser].keys, options: .atomic)
        }
        let id = try await stores[winner].graphID().hex
        let merge = try await devices[loser].run(
            ["join", "--merge", "g", id, "--yes"] + first.remote)
        #expect(merge.status == 0, "\(merge.text)")
        try await eventually("both have everything") {
            let (here, there) = (try await stores[0].nodes(), try await stores[1].nodes())
            return here == there && nodes.allSatisfy(here.contains)
        }
        #expect(try await refused().isEmpty)
    }

    /// The steps after the loss of a device (encryption.md, "A lost or stolen device"), without
    /// those at the provider and at Apple.
    @Test func keyIsReplaced() async throws {
        let (first, second, hash) = try await twoDevices()
        let one = try first.open(), two = try second.open()
        let old = try await one.graphID().hex
        #expect(try await first.run(["all-files", "g", "on"]).status == 0)
        try await eventually("it holds every file") { one.blobs.contains(hash) }
        try await eventually("the second has sent all") { try await two.unsentChanges().count == 0 }
        #expect(try await second.run(["pause", "g"]).status == 0)
        // An edit that comes too late, with a file.
        let content = try two.content(Data(repeating: 8, count: 80_000))
        let late = try await addNode(two, content)

        let seed = try LogStore.create(at: first.root.appending(path: "seed"), options: .test)
        let new = try await seed.graphID().hex
        #expect(new != old)
        #expect(try await first.run(["add", "seed"] + first.remote).status == 0)
        try await eventually("the new graph is there") {
            try objects(in: first.bucket, of: new).contains { $0.hasSuffix("directory") }
        }
        #expect(try await second.run(["resume", "g"]).status == 0)
        for device in [first, second] {
            let merge = try await device.run(["join", "--merge", "g", new, "--yes"] + first.remote)
            #expect(merge.status == 0, "\(merge.text)")
        }
        let retired = try await first.run(["retire", "seed"])
        #expect(retired.status == 0, "\(retired.text)")
        for store in [one, two] {
            try await eventually("the repairs and uploads are done") {
                let state = try await store.syncState(), unsent = try await store.unsentChanges()
                return state.graph.hex == new && state.repair == nil && unsent.count == 0
            }
        }
        for name in try objects(in: first.bucket, of: old) {
            try FileManager.default.removeItem(
                at: first.bucket.appending(path: "b").appending(path: name))
        }
        let node = try await addNode(two)
        for store in [one, two] {
            try await eventually("every edit is there") {
                let nodes = try await store.nodes()
                return nodes.contains(late) && nodes.contains(node)
            }
        }
        let file = try #require(content.hash)
        try await one.want(file)
        try await eventually("the late file") { one.blobs.contains(file) }
        #expect(try objects(in: first.bucket, of: old).isEmpty)
        let keys = try JSONSerialization.jsonObject(with: Data(contentsOf: first.keys))
        #expect((keys as? [String: Any])?.keys.sorted() == [old, new].sorted())
    }
}

/// Waits a minute for a request to get too old, beside the others.
@Suite struct RequestTests {
    /// A request ends with its command, however that ends.
    @Test func requestsEndWithTheirCommand() async throws {
        let (device, store, service) = try await syncing()
        try await eventually("nothing has to come first") {
            try await store.syncState().repair == nil
        }
        let id = try await store.deviceID()
        func isAsked() async throws -> Bool {
            try await store.retirement(of: id)?.isRequested == true
        }
        try await suspend(service, syncing: store)
        let interrupted = try device.start(["retire", "g", "--force"])
        try await eventually("it asks") { try await isAsked() }
        interrupted.process.interrupt()
        try await end(of: interrupted.process)
        #expect(interrupted.process.terminationStatus == 130)
        #expect(try String(contentsOf: interrupted.log, encoding: .utf8)
            .contains("The request was taken back, and nothing was done (interrupted)"))
        #expect(try await !isAsked())

        // One that was killed can't take it back. The engine finds it too old.
        let killed = try device.start(["retire", "g", "--force"])
        try await eventually("it asks again") { try await isAsked() }
        kill(killed.process.processIdentifier, SIGKILL)
        try await end(of: killed.process)
        try await Task.sleep(for: .seconds(61))
        #expect(try await isAsked())
        kill(service.processIdentifier, SIGCONT)
        try await eventually("the engine drops it") { try await !isAsked() }
        #expect(try await !store.syncState().isRetired)

        service.terminate()
        try await end(of: service)
        for words in [["retire", "g"], ["rejoin", "g"]] {
            let (status, text) = try await device.run(words)
            #expect(status == 1)
            #expect(text.contains("(sync-service-not-running)"), "\(text)")
        }
        #expect(try await !isAsked())
        #expect(try await store.deviceID() == id)
    }
}
