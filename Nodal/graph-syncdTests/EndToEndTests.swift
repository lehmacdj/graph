import Foundation
import GraphStore
import Testing

/// Locates this test bundle, next to which Xcode builds `graph-syncd`.
private final class BundleMarker {}

/// The built `graph-syncd`: `$GRAPH_SYNCD_EXECUTABLE`, or the executable of
/// the `graph-syncd.app` beside this test bundle.
private let executable: URL = {
    if let path = ProcessInfo.processInfo.environment["GRAPH_SYNCD_EXECUTABLE"] {
        return URL(filePath: path)
    }
    return Bundle(for: BundleMarker.self).bundleURL.deletingLastPathComponent()
        .appending(path: "graph-syncd.app/Contents/MacOS/graph-syncd")
}()

/// Waits until `condition` holds, checking every 100 ms; false after
/// `timeout`.
private func eventually(
    within timeout: Duration = .seconds(20), _ condition: () async throws -> Bool
) async throws -> Bool {
    let deadline = ContinuousClock.now + timeout
    while ContinuousClock.now < deadline {
        if try await condition() { return true }
        try await Task.sleep(for: .milliseconds(100))
    }
    return try await condition()
}

/// Child processes of one test, each logging to a file. Only processes
/// started here are ever signalled.
private final class Children {
    let directory: URL
    private var processes: [(name: String, process: Process)] = []

    init(directory: URL) {
        self.directory = directory
    }

    /// Discovery every half second: there is no push channel between
    /// devices, and the default interval is 30 seconds.
    static let environment = ProcessInfo.processInfo.environment
        .merging(["GRAPH_SYNCD_DISCOVERY_SECONDS": "0.5"]) { $1 }

    @discardableResult
    func start(_ name: String, _ arguments: [String]) throws -> Process {
        let log = directory.appending(path: "\(name).log")
        FileManager.default.createFile(atPath: log.path, contents: nil)
        let handle = try FileHandle(forWritingTo: log)
        let process = Process()
        process.executableURL = executable
        process.arguments = arguments
        process.environment = Self.environment
        process.standardOutput = handle
        process.standardError = handle
        process.standardInput = FileHandle.nullDevice
        try process.run()
        processes.append((name, process))
        return process
    }

    /// Runs a command to completion; its exit status and output.
    func run(_ name: String, _ arguments: [String]) async throws -> (Int32, String) {
        let process = try start(name, arguments)
        guard try await eventually({ !process.isRunning }) else {
            return (-1, "did not finish: \(log(name))")
        }
        return (process.terminationStatus, log(name))
    }

    func log(_ name: String) -> String {
        (try? String(contentsOf: directory.appending(path: "\(name).log"), encoding: .utf8)) ?? ""
    }

    var logs: String {
        processes.map { "--- \($0.name)\n\(log($0.name))" }.joined(separator: "\n")
    }

    /// SIGTERM to every process started here that still runs, then SIGKILL
    /// to any that has not exited ten seconds later.
    func stopAll() async {
        for (_, process) in processes where process.isRunning { process.terminate() }
        for (_, process) in processes {
            let exited = (try? await eventually(within: .seconds(10)) { !process.isRunning })
                ?? false
            if !exited { kill(process.processIdentifier, SIGKILL) }
        }
    }
}

@Suite(.serialized) struct EndToEndTests {
    @Test func twoDevicesSyncThroughOneBucket() async throws {
        let root = FileManager.default.temporaryDirectory
            .appending(path: "graph-syncd-e2e-\(UUID().uuidString)", directoryHint: .isDirectory)
        try FileManager.default.createDirectory(at: root, withIntermediateDirectories: true)
        let children = Children(directory: root)
        do {
            try await exercise(root: root, children: children)
        } catch {
            Issue.record(error, "\(children.logs)")
        }
        await children.stopAll()
    }

    private func exercise(root: URL, children: Children) async throws {
        #expect(FileManager.default.isExecutableFile(atPath: executable.path),
                "graph-syncd is not built at \(executable.path)")
        let graph = GraphID.random()
        let a = try await GraphStore.create(
            at: root.appending(path: "a"), mode: .synced, graphID: graph)
        let b = try await GraphStore.create(
            at: root.appending(path: "b"), mode: .synced, graphID: graph)
        let remote = root.appending(path: "remote", directoryHint: .isDirectory)
        func config(_ name: String) -> [String] {
            ["--config", root.appending(path: "\(name).json").path, "--no-launchctl"]
        }
        for (name, store) in [("a", a), ("b", b)] {
            let (status, output) = try await children.run("add-\(name)", config(name) + [
                "add", store.directory.path, "--endpoint", remote.absoluteString,
                "--bucket", "bucket", "--prefix", "graphs",
            ])
            #expect(status == 0, "\(output)")
        }

        let daemonA = try children.start("run-a", config("a") + ["run"])
        try children.start("run-b", config("b") + ["run"])
        let started = try await eventually {
            try EngineLock.isHeld(graph: a.directory) && EngineLock.isHeld(graph: b.directory)
        }
        try #require(started, "\(children.logs)")

        // Edits by clients on each device reach the other.
        let ab = GraphEdge(source: "a00000000000", label: "to", sink: "b00000000000")
        let ba = GraphEdge(source: "b00000000000", label: "to", sink: "a00000000000")
        try await a.insertEdge(ab)
        let reachedB = try await eventually { try await b.edges().contains(ab) }
        #expect(reachedB, "\(children.logs)")
        try await b.insertEdge(ba)
        let reachedA = try await eventually { try await a.edges().contains(ba) }
        #expect(reachedA, "\(children.logs)")

        // Data arrives as a reference; the blob is downloaded when wanted.
        let content = Data("the data of node n".utf8)
        try await a.setData(content, for: "n00000000000")
        let dataArrived = try await eventually { try await b.data(of: "n00000000000") != nil }
        try #require(dataArrived, "\(children.logs)")
        let hash = try #require(try await b.data(of: "n00000000000")?.hash)
        #expect(!b.blobs.contains(hash))
        let file = try await b.fetchBlob(hash, timeout: .seconds(20))
        #expect(try Data(contentsOf: file) == content)

        let (status, output) = try await children.run("status-a", config("a") + ["status"])
        #expect(status == 0)
        #expect(output.contains("engine: running"), "\(output)")
        #expect(output.contains("graph id: \(graph.hex)"), "\(output)")

        // A second service for the same graph waits for the lock and takes
        // over when the first stops.
        let daemonA2 = try children.start("run-a2", config("a") + ["run"])
        try await Task.sleep(for: .seconds(1))
        #expect(daemonA2.isRunning, "\(children.logs)")
        #expect(children.log("run-a2").contains("waiting for it to exit"), "\(children.logs)")
        daemonA.terminate()
        let firstExited = try await eventually(within: .seconds(15)) { !daemonA.isRunning }
        try #require(firstExited, "\(children.logs)")
        #expect(daemonA.terminationStatus == 0)
        #expect(daemonA.terminationReason == .exit)
        let tookOver = try await eventually { try EngineLock.isHeld(graph: a.directory) }
        #expect(tookOver, "\(children.logs)")
        let later = GraphEdge(source: "a00000000000", label: "later", sink: "b00000000000")
        try await a.insertEdge(later)
        let reachedBAgain = try await eventually { try await b.edges().contains(later) }
        #expect(reachedBAgain, "\(children.logs)")

        // Stopping uploads what is pending at once (the idle cut would wait
        // three seconds).
        let last = GraphEdge(source: "a00000000000", label: "last", sink: "b00000000000")
        try await a.insertEdge(last)
        daemonA2.terminate()
        let secondExited = try await eventually(within: .seconds(15)) { !daemonA2.isRunning }
        try #require(secondExited, "\(children.logs)")
        #expect(daemonA2.terminationStatus == 0)
        let uploaded = try await a.uploadedSeq()
        let lastOwn = try await a.lastOwnSeq()
        #expect(uploaded == lastOwn, "\(children.logs)")
        #expect(try !EngineLock.isHeld(graph: a.directory))
        let reachedBLast = try await eventually { try await b.edges().contains(last) }
        #expect(reachedBLast, "\(children.logs)")
    }
}
