#if os(macOS)
import Foundation
import GraphStore
import Testing
@testable import GraphLogStore
@testable import GraphSync

/// A disk of its own, which can be full.
private final class SmallDisk {
    let directory = temporaryGraphDirectory("disk")
    private let device: String
    private var ballast: [URL] = []

    init() throws {
        let image = directory.deletingLastPathComponent().appending(path: "image").path
        try FileManager.default.createDirectory(at: directory, withIntermediateDirectories: true)
        _ = try Self.hdiutil([
            "create", "-size", "200m", "-type", "SPARSE", "-fs", "APFS", "-volname", "full", image,
        ])
        let attached = try PropertyListSerialization.propertyList(
            from: try Self.hdiutil([
                "attach", "-nobrowse", "-plist", "-mountpoint", directory.path,
                "\(image).sparseimage",
            ]), format: nil) as? [String: Any]
        let entities = attached?["system-entities"] as? [[String: Any]]
        device = try #require(entities?.first?["dev-entry"] as? String)
    }

    deinit { _ = try? Self.hdiutil(["detach", "-force", device]) }

    private static func hdiutil(_ arguments: [String]) throws -> Data {
        let (process, output) = (Process(), Pipe())
        process.executableURL = URL(filePath: "/usr/bin/hdiutil")
        (process.arguments, process.standardOutput, process.standardError) =
            (arguments, output, FileHandle.nullDevice)
        try process.run()
        let data = output.fileHandleForReading.readDataToEndOfFile()
        process.waitUntilExit()
        try #require(process.terminationStatus == 0, "hdiutil \(arguments)")
        return data
    }

    /// Reserves what is free, which writes almost nothing, and writes to the rest.
    func fill() throws {
        func add(_ body: (Int32) -> Bool) throws -> Bool {
            let url = directory.appending(path: "ballast\(ballast.count)")
            let file = open(url.path, O_WRONLY | O_CREAT | O_CLOEXEC, 0o600)
            guard file >= 0 else { return false }
            defer { close(file) }
            ballast.append(url)
            return body(file)
        }
        var size: Int64 = 128 << 20
        while size >= 4_096 {
            let hasFit = try add { file in
                var request = fstore(
                    fst_flags: UInt32(F_ALLOCATEALL), fst_posmode: F_PEOFPOSMODE, fst_offset: 0,
                    fst_length: size, fst_bytesalloc: 0)
                // What lies beyond the end of a file is free again once the system forgets the file, which
                // it does when many others are in use.
                return fcntl(file, F_PREALLOCATE, &request) == 0 && ftruncate(file, size) == 0
            }
            if !hasFit { size /= 2 }
        }
        let page = [UInt8](repeating: 1, count: 4_096)
        _ = try add { file in
            while write(file, page, page.count) > 0 {}
            return true
        }
    }

    func empty() throws {
        for url in ballast.reversed() { try FileManager.default.removeItem(at: url) }
        ballast = []
    }
}

/// An engine on a disk that is really full: how much APFS shows as free then, and what SQLite can
/// still write, no error that a test makes up would tell.
@Suite(.serialized, .removingGraphs) struct FullDiskTests {
    let clock = TimeBox()

    @Test(.timeLimit(.forHangs), arguments: [0, 5]) func saysThatTheDiskIsFull(
        unsent: Int
    ) async throws {
        let disk = try SmallDisk()
        let directory = disk.directory.appending(path: "graph")
        _ = try LogStore.create(
            at: directory, mode: .synced, graph: testGraph, remote: testRemote,
            options: .test(now: { [clock] in clock.wall }))
        let device = try await TestDevice(InMemoryObjectStore(), clock, at: directory)
        _ = try await device.engine.completeCycle()
        for _ in 0..<unsent { try await device.addNode() }
        /// As another program does.
        func texts() async throws -> [String] {
            let state = try await GraphSyncState(
                of: LogStore(at: directory, options: .test(), readOnly: true), nil)
            return state.problems(of: directory, advice: .ge).map(\.text)
        }
        func goOn() async throws -> SyncEngine.Cycle {
            let cycle = await device.engine.cycle()
            clock.advance(by: max(.milliseconds(1), try #require(cycle.next) - clock.now))
            return cycle
        }
        #expect(try await texts() == [])

        try disk.fill()
        // The WAL has a little room left.
        while (try? await device.store.recordLook(began: clock.wall)) != nil {
            clock.advance(by: .milliseconds(1))
        }
        let start = clock.now
        var unrecorded: [String] = []
        while clock.now - start < .seconds(4 * 3_600) {
            unrecorded += [try await goOn().unrecorded].compactMap(\.self)
        }
        #expect(unrecorded.isEmpty == (unsent == 0))
        #expect(try await device.store.syncState().lastErrors == [])
        #expect(try await texts() == [
            "syncing the graph failed: the disk with the graph is full; free some space, and "
                + "syncing goes on by itself (disk-full) (sync-error)",
        ])

        try disk.empty()
        #expect(try await texts() == [])
        // However long the last failures would have it wait.
        #expect(try await goOn().sent == unsent)
        #expect(try await device.store.unsentChanges().count == 0)
        #expect(try await device.store.syncState().lastErrors == [])
    }

    /// The disk gets full in the middle of a change, not only at its COMMIT, since the change is larger
    /// than what SQLite keeps in memory. It also has rows of its own for its parts.
    @Test(.timeLimit(.forHangs)) func anEditIsWholeOrNotThere() async throws {
        let disk = try SmallDisk()
        var options = LogStore.Options.test()
        options.itemCap = 10_000
        let store = try LogStore.create(
            at: disk.directory.appending(path: "graph"), mode: .local, graph: testGraph,
            options: options)
        let node = try await store.edit { try $0.createNode() }
        @Sendable func addMany(_ graph: GraphEditor) throws {
            for _ in 0..<8_000 {
                let new = try graph.createNode()
                try graph.setData(.inline(Data(count: 1_000)), of: new)
                try graph.insertEdge(from: node, .node(node), to: new)
            }
        }
        let unsent = try await store.unsentChanges()
        try disk.fill()
        let error = await #expect(throws: GraphStoreError.self) { try await store.edit(addMany) }
        #expect(error?.description.contains("full") == true)
        #expect(try await store.view(of: node).outgoing.isEmpty)
        #expect(try await store.unsentChanges() == unsent)
        try disk.empty()
        try await store.edit(addMany)
        #expect(try await store.view(of: node).outgoing.count == 8_000)
    }
}
#endif
