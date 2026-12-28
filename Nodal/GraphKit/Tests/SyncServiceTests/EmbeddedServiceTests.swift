import Foundation
import GraphLogStore
import GraphStore
import GraphSync
@testable import SyncService
import Synchronization
import Testing

/// An app's Application Support directory, with the graphs and the service's files.
private struct App {
    let support: URL
    let keys: InMemoryGraphKeyStore
    let bucket: HangingBucket
    let remote = RemoteOptions(endpoint: "https://e.example", bucket: "b", prefix: "p")

    init(support: URL = temporaryDirectory(), sharing other: App? = nil) {
        self.support = support
        keys = other?.keys ?? InMemoryGraphKeyStore()
        bucket = other?.bucket ?? HangingBucket()
    }

    var file: URL { support.appending(path: "graph-syncd/config.json") }
    var configuration: ConfigurationFile { ConfigurationFile(url: file, base: support) }
    func graph(_ name: String) -> URL {
        support.appending(path: "Graphs/\(name)", directoryHint: .isDirectory)
    }
    func path(_ name: String) -> String { realPath(graph(name).path) }

    /// As when the app starts.
    @MainActor var service: EmbeddedService {
        var context = ServiceContext(
            configuration: configuration, workingDirectory: support, keys: keys,
            credentials: {
                let store = InMemoryCredentialStore()
                store.save(.init(accessKeyID: "A", secretAccessKey: "s"), for: remote.bucketID)
                return store
            }())
        context.bucket = { [bucket] _, _ in bucket }
        context.storeOptions = .test
        context.deviceName = { "phone" }
        return EmbeddedService(context: context)
    }

    func create(_ name: String, isSynced: Bool = true) async throws -> LogStore {
        try FileManager.default.createDirectory(
            at: support.appending(path: "Graphs"), withIntermediateDirectories: true)
        let store = try LogStore.create(at: graph(name), options: .test)
        try await store.write { _ = try $0.createNode() }
        if isSynced {
            _ = try await SyncSetup(remote: remote.remote, keys: keys).add(store, to: bucket)
            let graph = try await store.graphID()
            try configuration.change {
                $0.set(GraphConfiguration(directory: path(name), ConfiguredGraph(graph, remote: remote)))
            }
        }
        return store
    }

    /// Another device's copy of a graph in the bucket.
    func join(_ graph: GraphID, at name: String) async throws -> LogStore {
        try FileManager.default.createDirectory(
            at: support.appending(path: "Graphs"), withIntermediateDirectories: true)
        let setup = SyncSetup(remote: remote.remote, keys: keys)
        let copy = try await setup.create(
            graph, key: try await setup.find(graph, in: bucket), at: self.graph(name), options: .test)
        try configuration.change {
            $0.set(GraphConfiguration(directory: path(name), ConfiguredGraph(graph, remote: remote)))
        }
        return copy
    }

    func entry(_ name: String) throws -> ConfiguredGraph? {
        try configuration.load().graph(directory: path(name))?.graph
    }
}

/// A bucket in memory whose uploads never end while `hangs`, and whose files can't be downloaded
/// any more after `filesToRead`.
private final class HangingBucket: ObjectStore {
    let objects = InMemoryObjectStore()
    let hangs = Mutex(false)
    let filesToRead = Mutex(Int.max)
    /// How many of those requests hang now.
    let hangingReads = Mutex(0)
    let isHanging = Mutex(false)

    func put(
        _ key: String, _ content: ObjectContent, if condition: WriteCondition,
        onProgress: @escaping @Sendable () -> Void
    ) async throws -> WriteResult {
        if hangs.withLock({ $0 }) {
            isHanging.withLock { $0 = true }
            try await Task.sleep(for: .seconds(1_000))
        }
        return try await objects.put(key, content, if: condition, onProgress: onProgress)
    }
    func get(_ key: String, unless known: ETag?, limit: Int64?) async throws -> ReadResult {
        if key.contains("/blobs/"), filesToRead.withLock({ $0 -= 1; return $0 < 0 }) {
            hangingReads.withLock { $0 += 1 }
            defer { hangingReads.withLock { $0 -= 1 } }
            try await Task.sleep(for: .seconds(1_000))
        }
        return try await objects.get(key, unless: known, limit: limit)
    }
    func get(_ key: String, range: Range<Int64>, of etag: ETag) async throws -> RangeResult {
        try await objects.get(key, range: range, of: etag)
    }
    func head(_ key: String) async throws -> ObjectInfo? { try await objects.head(key) }
    func delete(_ key: String) async throws { try await objects.delete(key) }
    func list(
        prefix: String, delimiter: String?, startAfter: String?, continuationToken: String?,
        maxKeys: Int?
    ) async throws -> ListPage {
        try await objects.list(
            prefix: prefix, delimiter: delimiter, startAfter: startAfter,
            continuationToken: continuationToken, maxKeys: maxKeys)
    }
}

@MainActor private func eventually(
    _ comment: Comment, sourceLocation: SourceLocation = #_sourceLocation,
    _ condition: @MainActor () async throws -> Bool
) async throws {
    let end = ContinuousClock.now + .seconds(30)
    while ContinuousClock.now < end {
        if try await condition() { return }
        try await Task.sleep(for: .milliseconds(50))
    }
    #expect(try await condition(), comment, sourceLocation: sourceLocation)
}

/// The service as the iOS app runs it.
@MainActor
@Suite struct EmbeddedServiceTests {
    /// The file has no path of the app's container, which can be another one after an update.
    @Test func containerMoves() async throws {
        let app = App()
        _ = try await app.create("g")
        let text = try String(contentsOf: app.file, encoding: .utf8)
        #expect(text.contains("\"directory\" : \"Graphs/g\""))
        #expect(!text.contains(app.support.lastPathComponent))
        #expect(try app.configuration.load().graphs.map(\.directory) == [app.path("g")])

        let support = temporaryDirectory().appending(path: "new", directoryHint: .isDirectory)
        try FileManager.default.moveItem(at: app.support, to: support)
        let moved = App(support: support, sharing: app)
        #expect(try moved.configuration.load().graphs.map(\.directory) == [moved.path("g")])
        try await moved.configuration.entry(directory: moved.path("g")).change {
            $0?.pausedSince = .now
        }
        #expect(try moved.entry("g")?.isPaused == true)
        #expect(try moved.configuration.load().graphs.count == 1)
        // One that is somewhere else keeps its path.
        try moved.configuration.change {
            $0.set(GraphConfiguration(directory: "/else/g", ConfiguredGraph(testGraph, remote: app.remote)))
        }
        #expect(try String(contentsOf: moved.file, encoding: .utf8).contains("\"/else/g\""))
    }

    /// The app goes to the background and comes back. What it sent at last is announced.
    @Test func stopsAndStartsAgain() async throws {
        let app = App(), store = try await app.create("g"), service = app.service
        await service.start().value
        await service.start().value
        try await eventually("everything is sent") { try await store.unsentChanges().count == 0 }
        try await store.write { _ = try $0.createNode() }
        await service.stop().value
        #expect(try await store.unsentChanges().count == 0)
        #expect(try !EngineLock.isHeld(graph: store.directory))
        await service.stop().value

        try await store.write { _ = try $0.createNode() }
        #expect(try await store.unsentChanges().count == 1)
        await service.start().value
        try await eventually("the engine runs again") { try await store.unsentChanges().count == 0 }
        await service.stop().value
        let own = try await store.syncState().device
        #expect(try await store.devices().first { $0.device == own }?.name == "phone")
    }

    /// The system gives less time than the last upload takes.
    @Test func hurries() async throws {
        let app = App(), store = try await app.create("g"), service = app.service
        await service.start().value
        try await eventually("everything is sent") { try await store.unsentChanges().count == 0 }
        app.bucket.hangs.withLock { $0 = true }
        try await store.write { _ = try $0.createNode() }
        try await eventually("an upload hangs") { app.bucket.isHanging.withLock { $0 } }
        let start = ContinuousClock.now
        let stopped = service.stop()
        try await Task.sleep(for: .milliseconds(300))
        service.hurry()
        await stopped.value
        #expect(ContinuousClock.now - start < .seconds(10))
        #expect(try !EngineLock.isHeld(graph: store.directory))
        #expect(try await store.unsentChanges().count == 1)

        app.bucket.hangs.withLock { $0 = false }
        await service.start().value
        try await eventually("it is sent later") { try await store.unsentChanges().count == 0 }
        await service.stop().value
    }

    private enum Ending: CaseIterable { case pause, background, endOfTime }

    /// Each way to end it that the app has ends many downloads at once, and the next start goes on
    /// with them.
    @Test(arguments: Ending.allCases) private func endsDownloads(by ending: Ending) async throws {
        let app = App(), store = try await app.create("g")
        try await store.write { transaction in
            for i in 0..<60 {
                let content = try store.content(Data(repeating: UInt8(i), count: 2_000))
                try transaction.setData(content, of: try transaction.createNode())
            }
        }
        await app.service.refresh().value
        let other = App(sharing: app), service = other.service
        let copy = try await other.join(store.graphID(), at: "g")
        let entry = other.configuration.entry(directory: other.path("g"))
        await service.refresh().value
        try await copy.keepAllFiles(true)

        app.bucket.filesToRead.withLock { $0 = 30 }
        await service.start().value
        try await eventually("downloads hang") { app.bucket.hangingReads.withLock { $0 } == 16 }
        let recovery = GraphRecovery(copy, entry: entry)
        let start = ContinuousClock.now
        switch ending {
        case .pause:
            try await recovery.pause()
            try await recovery.waitForPause()
        case .background: await service.stop().value
        case .endOfTime:
            app.bucket.hangs.withLock { $0 = true }
            try await copy.write { _ = try $0.createNode() }
            let stopped = service.stop()
            try await eventually("the last upload hangs") { app.bucket.isHanging.withLock { $0 } }
            // It doesn't share the connection with downloads.
            #expect(app.bucket.hangingReads.withLock { $0 } == 0)
            service.hurry()
            await stopped.value
            app.bucket.hangs.withLock { $0 = false }
        }
        #expect(ContinuousClock.now - start < .seconds(10))
        #expect(try !EngineLock.isHeld(graph: copy.directory))
        let left = try FileManager.default.contentsOfDirectory(atPath: copy.blobs.root.path)
        #expect(left.allSatisfy { !$0.hasPrefix(".") })
        let wants = try await copy.wants()
        #expect(wants.count >= 30 && wants.allSatisfy { $0.error == nil && $0.attempts == 0 })
        // What isn't wanted any more is here.
        #expect(try await copy.filesToDownload().all.files <= wants.count)

        app.bucket.filesToRead.withLock { $0 = .max }
        if ending == .pause { try await recovery.resume() } else { await service.start().value }
        try await eventually("all are here") { try await copy.wants().isEmpty }
        #expect(try await copy.filesToDownload().all.files == 0)
        await service.stop().value
    }

    /// In the background, the app sends what waits and looks for what others have sent, and ends.
    @Test func refreshes() async throws {
        let app = App(), store = try await app.create("g"), service = app.service
        await service.start().value
        try await eventually("everything is sent") { try await store.unsentChanges().count == 0 }
        await service.stop().value
        let other = App(sharing: app)
        let copy = try await other.join(store.graphID(), at: "g")
        await other.service.refresh().value
        #expect(try await copy.nodes() == store.nodes())

        try await copy.write { _ = try $0.createNode() }
        await other.service.refresh().value
        #expect(try await copy.unsentChanges().count == 0)
        await service.refresh().value
        #expect(try await store.nodes() == copy.nodes())
        #expect(try !EngineLock.isHeld(graph: store.directory))

        // It ends when the time is up, or when the app comes to the foreground.
        for isUp in [true, false] {
            app.bucket.hangs.withLock { $0 = true }
            app.bucket.isHanging.withLock { $0 = false }
            try await store.write { _ = try $0.createNode() }
            let refresh = service.refresh()
            try await eventually("an upload hangs") { app.bucket.isHanging.withLock { $0 } }
            app.bucket.hangs.withLock { $0 = false }
            if isUp { service.hurry() } else { service.start() }
            await refresh.value
        }
        try await eventually("it is sent") { try await store.unsentChanges().count == 0 }
        await service.stop().value
    }

    /// The time for a refresh can run out when the app is already back in the foreground.
    @Test func lateHurry() async throws {
        let app = App(), store = try await app.create("g"), service = app.service
        await service.refresh().value
        await service.start().value
        service.hurry()
        try await store.write { _ = try $0.createNode() }
        try await eventually("it goes on") { try await store.unsentChanges().count == 0 }

        // One that comes before the service has begun to stop counts.
        try await eventually("an engine runs") { try EngineLock.isHeld(graph: store.directory) }
        app.bucket.hangs.withLock { $0 = true }
        try await store.write { _ = try $0.createNode() }
        let stopped = service.stop()
        service.hurry()
        await stopped.value
        #expect(try await store.unsentChanges().count == 1)
        app.bucket.hangs.withLock { $0 = false }
        await service.start().value
        try await eventually("it is sent") { try await store.unsentChanges().count == 0 }
        await service.stop().value
    }

    /// Whatever has a mark when the app starts was interrupted. The user's pause stays.
    @Test(arguments: [false, true]) func finishesInterruptedRecoveries(isPaused: Bool) async throws {
        let app = App(), moving = try await app.create("moving")
        let merging = try await app.create("merging"), local = try await app.create("local", isSynced: false)
        _ = try await app.create("untouched")
        let since = isPaused ? Date(timeIntervalSince1970: 1_700_000_000) : nil
        for name in ["moving", "merging"] {
            try await app.configuration.entry(directory: app.path(name)).change {
                $0?.pausedSince = since
                $0?.recoveries = [RecoveryMark(name == "moving" ? .move : .merge)]
            }
        }
        // The step of a merge was done, but not its change of the configuration.
        var target = app.remote
        target.prefix = "q"
        for store in [merging, local] {
            let state = try await store.syncState()
            let key = try await merging.syncState().key!
            try await store.merge(into: testGraph, at: target, key: key, from: state)
        }

        let before = try app.entry("untouched")
        await app.service.finishInterrupted(in: ["moving", "merging", "local", "untouched"].map(app.graph)).value
        let graph = try await moving.graphID()
        #expect(try app.entry("moving") == ConfiguredGraph(graph, remote: app.remote, pausedSince: since))
        #expect(try app.entry("merging") == ConfiguredGraph(testGraph, remote: target, pausedSince: since))
        #expect(try app.entry("local") == ConfiguredGraph(testGraph, remote: target))
        #expect(try app.entry("untouched") == before)
        for store in [moving, merging, local] { #expect(try await store.pendingMerge() == nil) }
    }

    /// Nobody waits for the end of an interrupted merge, so a notice says what was lost with an entry
    /// that couldn't be read.
    @Test func tellsOfALostPause() async throws {
        let app = App(), store = try await app.create("g")
        try changeEntry(in: app.file) {
            $0["bucket"] = nil
            $0["region"] = "eu-west-1"
            $0["pausedSince"] = "2027-01-15T08:00:00Z"
        }
        var target = app.remote
        target.prefix = "q"
        let state = try await store.syncState()
        try await store.merge(into: testGraph, at: target, key: state.key!, from: state)
        // Only the first start finds something to end.
        for _ in 0..<2 { await app.service.finishInterrupted(in: [app.graph("g")]).value }
        #expect(try app.entry("g") == ConfiguredGraph(testGraph, remote: target))
        let notices = try await store.notices()
        #expect(notices.count == 2 && notices.allSatisfy { $0.hasPrefix("entry replaced: ") })
        #expect(notices.first?.contains("It had a pause, which is lost") == true)
        #expect(notices.last?.contains("the region eu-west-1") == true)
        let shown = SyncAdvice.app.adapted(try #require(notices.first), of: app.graph("g"))
        #expect(shown.contains("“Pause” in the sync settings pauses it (stop-lost)"))
    }

    /// A graph that can't be opened doesn't keep the others from it, and stays stopped.
    @Test func damagedGraphStaysStopped() async throws {
        let app = App()
        _ = try await app.create("good")
        _ = try await app.create("gone")
        for name in ["gone", "good"] {
            try await app.configuration.entry(directory: app.path(name)).change {
                $0?.recoveries = [RecoveryMark(.rebuild)]
            }
        }
        let gone = app.path("gone")
        try FileManager.default.removeItem(at: app.graph("gone"))
        await app.service.finishInterrupted(in: [app.graph("good")]).value
        #expect(try app.entry("good")?.isStopped == false)
        #expect(try app.configuration.load().graphs.first { $0.directory == gone }?.graph.isStopped == true)
    }
}
