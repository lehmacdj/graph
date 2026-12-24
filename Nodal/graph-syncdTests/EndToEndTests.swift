import Foundation
import GraphLog
import GraphLogStore
import GraphStore
import Testing

/// Locates this test bundle, next to which Xcode builds `graph-syncd`.
private final class BundleMarker {}

private let executable = Bundle(for: BundleMarker.self).bundleURL.deletingLastPathComponent()
    .appending(path: "graph-syncd.app/Contents/MacOS/graph-syncd")

private func newDirectory() throws -> URL {
    let url = FileManager.default.temporaryDirectory
        .appending(path: "graph-syncd-\(UUID().uuidString)", directoryHint: .isDirectory)
    try FileManager.default.createDirectory(at: url, withIntermediateDirectories: true)
    return url
}

/// One device: a configuration, keys and credentials in files of its own. The test edits its
/// graphs in this process, as `ge` does in another one than the service.
private final class Device {
    let root: URL
    let bucket: URL
    /// The keys of a graph reach every device of a person.
    let keys: URL
    private var processes: [Process] = []
    private var logs = 0

    init(sharing other: Device? = nil) throws {
        root = try newDirectory()
        bucket = other?.bucket ?? root.appending(path: "remote", directoryHint: .isDirectory)
        keys = other?.keys ?? root.appending(path: "keys.json")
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
    var graph: String { root.appending(path: "g").path }
    var configuration: URL { root.appending(path: "support/config.json") }

    /// Starts the program, with its output in a file.
    func start(_ arguments: [String], input: String? = nil) throws -> (process: Process, log: URL) {
        logs += 1
        let log = root.appending(path: "\(logs).log")
        FileManager.default.createFile(atPath: log.path, contents: nil)
        let process = Process()
        process.executableURL = executable
        process.currentDirectoryURL = root
        process.arguments = arguments + [
            "--config", configuration.path, "--no-launchctl", "--keys-file", keys.path,
            "--credentials-file", root.appending(path: "credentials.json").path,
        ]
        let output = try FileHandle(forWritingTo: log)
        (process.standardOutput, process.standardError) = (output, output)
        if let input {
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

    func run(
        _ arguments: [String], input: String? = nil
    ) async throws -> (status: Int32, text: String) {
        let (process, log) = try start(arguments, input: input)
        try await end(of: process)
        return (process.terminationStatus, try String(contentsOf: log, encoding: .utf8))
    }

    func open() throws -> LogStore { try LogStore(at: root.appending(path: "g")) }

    func create() async throws -> LogStore {
        let store = try LogStore.create(at: root.appending(path: "g"))
        _ = try await addNode(store)
        return store
    }
}

private func end(of process: Process) async throws {
    try await eventually("the program ends", within: .seconds(90)) { !process.isRunning }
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
private func eventually(
    _ comment: Comment, within time: Duration = .seconds(40),
    sourceLocation: SourceLocation = #_sourceLocation, _ condition: () async throws -> Bool
) async throws {
    let end = ContinuousClock.now + time
    while ContinuousClock.now < end {
        if try await condition() { return }
        DarwinNotification.post("io.github.lehmacdj.graph-syncd.configuration-changed")
        try await Task.sleep(for: .milliseconds(200))
    }
    try #require(try await condition(), comment, sourceLocation: sourceLocation)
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

    /// An interruption ends a wait, and leaves nothing paused.
    @Test func interruptions() async throws {
        let device = try Device()
        let store = try await device.create()
        #expect(try await device.run(["add", "g"] + device.remote).status == 0)
        let service = try device.start(["run"])
        try await eventually("everything is sent") { try await store.unsentChanges().count == 0 }
        // It keeps the lock, and does nothing.
        kill(service.process.processIdentifier, SIGSTOP)
        for (command, shown) in [("repair", "Reading what the bucket holds"), ("rebuild", "Waiting for")] {
            let (process, log) = try device.start([command, "g"])
            func text() throws -> String { try String(contentsOf: log, encoding: .utf8) }
            try await eventually("it waits") { try text().contains(shown) }
            process.interrupt()
            try await end(of: process)
            #expect(process.terminationReason == .exit)
            #expect(process.terminationStatus == 130)
            #expect(try text().contains("(interrupted)"))
        }
        #expect(!(try String(contentsOf: device.configuration, encoding: .utf8)).contains("paused"))
        kill(service.process.processIdentifier, SIGCONT)
        try await eventually("the repair goes on") { try await store.syncState().repair == nil }
    }

    /// Programs that change the configuration at once lose nothing.
    @Test func configurationChangedAtOnce() async throws {
        let device = try Device()
        var processes: [Process] = []
        for i in 0..<12 { _ = try LogStore.create(at: device.root.appending(path: "g\(i)")) }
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
        #expect(usage.text.hasPrefix("graph-syncd: Unknown command frobnicate"))
        #expect(try await device.run(["help"]).status == 0)
        #expect(try await device.run(["status"]).text.contains("No graphs are configured"))
        #expect(try await device.run(["repair", "g"]).status == 1)

        let set = try await device.run(
            ["set-credentials", "--access-key-id", "AK"], input: "s3cr3t\n")
        #expect(set.status == 0)
        #expect(set.text == "Stored the credentials for AK in "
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

    /// As launchd would start it now. It must not start again and again.
    @Test func runWithoutAPlaceForKeys() throws {
        let process = Process()
        process.executableURL = executable
        process.arguments = ["run", "--config", try newDirectory().appending(path: "c.json").path]
        process.standardError = FileHandle.nullDevice
        try process.run()
        process.waitUntilExit()
        #expect(process.terminationStatus == 0)
    }
}
