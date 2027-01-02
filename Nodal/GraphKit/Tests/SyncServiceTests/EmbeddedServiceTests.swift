import Foundation
@testable import GraphLogStore
import GraphStore
@testable import GraphSync
import ObjectStoreTesting
@testable import SyncService
import Synchronization
import Testing

/// An app's Application Support directory, with the graphs and the service's files.
private struct App {
    let support: URL
    let keys: InMemoryGraphKeyStore
    let bucket: HangingBucket
    let clock = Clock()
    let remote: RemoteOptions

    init(
        support: URL = temporaryDirectory(), sharing other: App? = nil,
        endpoint: String = "https://e.example"
    ) {
        self.support = support
        remote = RemoteOptions(endpoint: endpoint, bucket: "b", prefix: "p")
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
    @MainActor var service: EmbeddedService { service { _ in } }
    @MainActor func service(log: @escaping @Sendable (String) -> Void) -> EmbeddedService {
        EmbeddedService(context: context(log: log))
    }
    func context(log: @escaping @Sendable (String) -> Void = { _ in }) -> ServiceContext {
        var context = ServiceContext(
            configuration: configuration, workingDirectory: support, keys: keys,
            credentials: {
                let store = InMemoryCredentialStore()
                store.save(.init(accessKeyID: "A", secretAccessKey: "s"), for: remote.bucketID)
                return store
            }())
        context.bucket = { [bucket] _, _ in bucket }
        context.storeOptions = .test
        context.storeOptions.now = { [clock] in clock.now }
        context.deviceName = { "phone" }
        context.errorOutput = log
        // How long something takes says nothing.
        (context.patience, context.lockPatience) = (.seconds(3_600), .seconds(3_600))
        context.adjustEngine = {
            // So a stop that waits for the last upload, though it shouldn't, hangs.
            $0.sleep = { try await Task.sleep(for: $0 == SyncEngine.longestLastUpload ? .seconds(100_000) : $0) }
        }
        return context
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

/// What programs take for the time, in milliseconds.
private final class Clock: Sendable {
    private let time = Mutex(LogStore.Options.test.now())
    var now: Int64 { time.withLock { $0 } }
    func advance(hours: Int64) { time.withLock { $0 += hours * 3_600_000 } }
}

/// A bucket in memory whose uploads take `time` while `hangs`, by default for ever, and whose files can't be downloaded
/// any more after `filesToRead`.
private final class HangingBucket: PassingObjectStore {
    let base: any ObjectStore = InMemoryObjectStore()
    let hangs = Mutex(false)
    let time = Mutex(Duration.seconds(1_000))
    let filesToRead = Mutex(Int.max)
    let isOffline = Mutex(false)
    /// How many of those requests hang now.
    let hangingReads = Mutex(0)
    let isHanging = Mutex(false)

    func put(
        _ key: String, _ content: ObjectContent, if condition: WriteCondition,
        onProgress: @escaping @Sendable (Int64) -> Void
    ) async throws -> WriteResult {
        if hangs.withLock({ $0 }) {
            isHanging.withLock { $0 = true }
            try await Task.sleep(for: time.withLock { $0 })
        }
        return try await base.put(key, content, if: condition, onProgress: onProgress)
    }
    func get(_ key: String, unless known: ETag?, limit: Int64?) async throws -> ReadResult {
        if key.contains("/blobs/"), filesToRead.withLock({ $0 -= 1; return $0 < 0 }) {
            hangingReads.withLock { $0 += 1 }
            defer { hangingReads.withLock { $0 -= 1 } }
            try await Task.sleep(for: .seconds(1_000))
        }
        return try await base.get(key, unless: known, limit: limit)
    }
    func list(
        prefix: String, delimiter: String?, startAfter: String?, continuationToken: String?,
        maxKeys: Int?
    ) async throws -> ListPage {
        if isOffline.withLock({ $0 }) { throw URLError(.notConnectedToInternet) }
        return try await base.list(
            prefix: prefix, delimiter: delimiter, startAfter: startAfter,
            continuationToken: continuationToken, maxKeys: maxKeys)
    }
}

/// While it `isMeeting`, no upload of a graph goes on before each of the graphs has begun one.
private final class MeetingBucket: PassingObjectStore {
    let base: any ObjectStore
    let isMeeting = Mutex(false)
    private let missing: Mutex<Set<String>>

    init(base: any ObjectStore, graphs: Set<String>) {
        self.base = base
        missing = Mutex(graphs)
    }

    func put(
        _ key: String, _ content: ObjectContent, if condition: WriteCondition,
        onProgress: @escaping @Sendable (Int64) -> Void
    ) async throws -> WriteResult {
        if isMeeting.withLock({ $0 }) {
            missing.withLock { graphs in graphs = graphs.filter { !key.contains($0) } }
            while missing.withLock({ !$0.isEmpty }) {
                try await Task.sleep(for: .milliseconds(10))
            }
        }
        return try await base.put(key, content, if: condition, onProgress: onProgress)
    }
}

@MainActor private func eventually(
    _ comment: Comment, sourceLocation: SourceLocation = #_sourceLocation,
    _ condition: @MainActor () async throws -> Bool
) async throws {
    do {
        while try await !condition() { try await Task.sleep(for: .milliseconds(50)) }
    } catch is CancellationError {
        Issue.record(comment, sourceLocation: sourceLocation)
        throw CancellationError()
    }
}

/// The service as the iOS app runs it.
@MainActor
@Suite(.timeLimit(.forHangs)) struct EmbeddedServiceTests {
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
        try await untilEngineLockIsFree(of: store.directory)
        await service.stop().value

        try await store.write { _ = try $0.createNode() }
        #expect(try await store.unsentChanges().count == 1)
        await service.start().value
        try await eventually("the engine runs again") { try await store.unsentChanges().count == 0 }
        await service.stop().value
        let own = try await store.syncState().device
        #expect(try await store.devices().first { $0.device == own }?.name == "phone")
    }

    /// The user pauses the graph right after an edit, for which the engine would still have waited.
    @Test func pauseSendsWhatIsLeft() async throws {
        let app = App(), store = try await app.create("g"), service = app.service
        await service.start().value
        try await eventually("everything is sent") { try await store.unsentChanges().count == 0 }
        let recovery = GraphRecovery(
            store, entry: app.configuration.entry(directory: app.path("g")))
        try await store.write { _ = try $0.createNode() }
        try await recovery.pause()
        try await recovery.waitForPause()
        #expect(try await store.unsentChanges().count == 0)
        await service.stop().value
    }

    /// An app that keeps all files and comes back doesn't read the whole log again.
    @Test func remembersWhatIsPinned() async throws {
        let app = App(), store = try await app.create("g"), context = app.context()
        let service = EmbeddedService(context: context)
        try await store.keepAllFiles(true)
        for byte in 1...30 as ClosedRange<UInt8> {
            try await store.write {
                try $0.setData(store.content(Data(repeating: byte, count: 2_000)), of: $0.createNode())
            }
        }
        await service.start().value
        try await eventually("all are pinned") { try await store.pins() == 30 }
        await service.stop().value
        let again = try await store.statements(toPinSince: context.pinnedFiles[store])
        #expect(try await store.statements(toPinSince: PinnedFiles()) > again + 30)
    }

    /// A Mac that is offline can have its bucket on a drive.
    @Test func aDirectoryNeedsNoConnection() async throws {
        let app = App(endpoint: "file:///bucket"), store = try await app.create("g")
        let content = try store.content(Data(repeating: 1, count: 2_000))
        try await store.write { try $0.setData(content, of: try $0.createNode()) }
        var context = app.context()
        context.conditions = { AsyncStream { $0.yield(.init(isMetered: nil, savesPower: true)) } }
        let service = EmbeddedService(context: context)
        await service.start().value
        try await eventually("everything is sent") { try await store.unsentChanges().count == 0 }
        try FileManager.default.removeItem(at: store.blobs.url(for: content.hash!))
        try await store.keepAllFiles(true)
        try await eventually("the file comes") { store.blobs.contains(content.hash!) }
        await service.stop().value
    }

    /// Nothing is cut short unless the system says that the time is up.
    @Test func stopWaitsForTheLastUpload() async throws {
        let app = App(), store = try await app.create("g"), service = app.service
        await service.start().value
        try await eventually("everything is sent") { try await store.unsentChanges().count == 0 }
        app.bucket.hangs.withLock { $0 = true }
        try await store.write { _ = try $0.createNode() }
        try await eventually("an upload is under way") { app.bucket.isHanging.withLock { $0 } }
        #expect(try await store.unsentChanges().count == 1)
        // From the last upload on.
        app.bucket.time.withLock { $0 = .seconds(1) }
        await service.stop().value
        #expect(try await store.unsentChanges().count == 0)
    }

    /// The system gives all graphs together little more than what the last upload of one may take.
    @Test func sendsWhatIsLeftOfAllGraphsAtOnce() async throws {
        let app = App(), names = ["one", "two"]
        var stores: [LogStore] = []
        for name in names { stores.append(try await app.create(name)) }
        let bucket = MeetingBucket(base: app.bucket, graphs: try await [
            stores[0].graphID().hex, stores[1].graphID().hex,
        ])
        var context = app.context()
        context.bucket = { _, _ in bucket }
        // Otherwise the edits would soon be sent without the stop.
        context.adjustEngine = {
            $0.sleep = { time in
                let isLimit = time == SyncEngine.longestLastUpload
                try await Task.sleep(for: isLimit ? time : .seconds(3_600))
            }
        }
        let service = EmbeddedService(context: context)
        await service.start().value
        for store in stores {
            try await eventually("all is sent") { try await store.unsentChanges().count == 0 }
        }
        bucket.isMeeting.withLock { $0 = true }
        for store in stores { try await store.write { _ = try $0.createNode() } }
        await service.stop().value
        for store in stores { #expect(try await store.unsentChanges().count == 0) }
    }

    /// Reading works, so nothing else would say why the graph doesn't sync.
    @Test(arguments: [false, true]) func logsWhatTheStatusCannotSay(isOnce: Bool) async throws {
        let app = App(), store = try await app.create("g"), log = Mutex("")
        let service = app.service { line in log.withLock { $0 += line + "\n" } }
        try await store.run(
            """
            CREATE TRIGGER refuse BEFORE INSERT ON sync_state
            BEGIN SELECT RAISE(ABORT, 'refused (test)'); END
            """)
        if isOnce {
            await service.refresh().value
        } else {
            await service.start().value
            try await eventually("the log says it") {
                log.withLock { $0.contains("can't be written") }
            }
            await service.stop().value
        }
        let said = log.withLock { $0 }.components(separatedBy: "\n")
            .filter { $0.contains("can't be written") }
        #expect(said.first?.contains("The status of \(app.path("g")) can't be written") == true)
        #expect(said.first?.contains("refused (test)") == true)
        #expect(Set(said).count == said.count)
        #expect(try await store.syncState().lastErrors == [])
    }

    private static let hour: Int64 = 3_600_000

    /// Of a time in which the app isn't open, only the first hours count for a failure, however long it
    /// is, also if the app has ended meanwhile, and if the system lets it refresh more often than that.
    @Test(arguments: [false, true]) func failuresOfAClosedApp(hasEnded: Bool) async throws {
        let app = App(), store = try await app.create("g")
        var service = app.service
        app.bucket.isOffline.withLock { $0 = true }
        func since() async throws -> Int64? { try await store.syncState().failingSince }
        func isRed() async throws -> Bool {
            let state = try await GraphSyncState(of: store, app.entry("g"))
            let now = Date(timeIntervalSince1970: Double(app.clock.now) / 1_000)
            let problems = state.problems(of: store.directory, advice: .app, now: now)
            let error = try #require(problems.first { $0.code == "sync-error" })
            return error.kind == .repair
        }
        func open() async throws {
            if hasEnded { service = app.service }
            await service.start().value
            try await eventually("an engine runs") { try EngineLock.isHeld(graph: store.directory) }
        }
        try await open()
        let start = app.clock.now
        try await eventually("a failure") { try await since() == start }

        // Not open for three days.
        await service.stop().value
        for _ in 1...18 {
            app.clock.advance(hours: 4)
            if hasEnded { service = app.service }
            await service.refresh().value
            #expect(try await since() == start)
        }
        try await open()
        #expect(try await since() == start + 66 * Self.hour)
        #expect(try await !isRed())
        // It lasts while the app is open.
        app.clock.advance(hours: 17)
        #expect(try await !isRed())
        app.clock.advance(hours: 1)
        #expect(try await isRed())
        // That doesn't end with a short time away.
        await service.stop().value
        app.clock.advance(hours: 5)
        try await open()
        #expect(try await isRed())
        await service.stop().value
    }

    /// A failure that lasts shows also in an app that is open for only a few minutes each day.
    @Test func failuresOfAnAppThatIsHardlyOpen() async throws {
        let app = App(), store = try await app.create("g"), service = app.service
        app.bucket.isOffline.withLock { $0 = true }
        await service.start().value
        let start = app.clock.now
        try await eventually("a failure") { try await store.syncState().failingSince == start }
        for day in 1...4 {
            await service.stop().value
            app.clock.advance(hours: 24)
            await service.start().value
            let since = try #require(try await store.syncState().failingSince)
            #expect(app.clock.now - since == Int64(day) * 6 * Self.hour)
        }
        await service.stop().value
    }

    /// The service of a Mac leaves out all of the time in which it didn't run, and that of a pause
    /// once.
    @Test func failuresOfAStoppedService() async throws {
        let app = App(), store = try await app.create("g")
        let entry = app.configuration.entry(directory: app.path("g"))
        app.bucket.isOffline.withLock { $0 = true }
        func since() async throws -> Int64? { try await store.syncState().failingSince }
        func run() async throws {
            let (ends, end) = AsyncStream.makeStream(of: Void.self)
            var context = app.context()
            context.adjustEngine = { $0.didCycle = { _ in end.yield() } }
            let service = Task { [context] in await ServiceRunner(context: context).serve(until: ends) }
            await service.value
        }
        try await run()
        let start = try #require(try await since())
        app.clock.advance(hours: 63)
        try await run()
        #expect(try await since() == start + 63 * Self.hour)
        try await entry.change {
            $0?.pausedSince = Date(timeIntervalSince1970: Double(app.clock.now) / 1_000)
        }
        app.clock.advance(hours: 72)
        try await GraphRecovery(store, entry: entry).resume()
        try await run()
        #expect(try await since() == start + 135 * Self.hour)
    }

    /// The end of the pause leaves out all of its time, and nothing is left out twice.
    @Test func pauseOfAClosedApp() async throws {
        let app = App(), store = try await app.create("g"), service = app.service
        app.bucket.isOffline.withLock { $0 = true }
        await service.start().value
        let start = app.clock.now
        try await eventually("a failure") { try await store.syncState().failingSince == start }
        let entry = app.configuration.entry(directory: app.path("g"))
        try await entry.change { $0?.pausedSince = .now }
        await service.stop().value
        app.clock.advance(hours: 72)
        await service.start().value
        #expect(try await store.syncState().failingSince == start)
        await service.stop().value
    }

    /// The system gives less time than the last upload takes.
    @Test func hurries() async throws {
        let app = App(), store = try await app.create("g"), service = app.service
        await service.start().value
        try await eventually("everything is sent") { try await store.unsentChanges().count == 0 }
        app.bucket.hangs.withLock { $0 = true }
        try await store.write { _ = try $0.createNode() }
        try await eventually("an upload hangs") { app.bucket.isHanging.withLock { $0 } }
        let stopped = service.stop()
        try await Task.sleep(for: .milliseconds(300))
        service.hurry()
        await stopped.value
        try await untilEngineLockIsFree(of: store.directory)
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
        try await untilEngineLockIsFree(of: copy.directory)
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
        try await untilEngineLockIsFree(of: store.directory)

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
        let app = App()
        _ = try await app.create("moving")
        _ = try await app.create("rebuilding")
        _ = try await app.create("untouched")
        let since = isPaused ? Date(timeIntervalSince1970: 1_700_000_000) : nil
        var wanted: [String: ConfiguredGraph] = [:]
        for name in ["moving", "rebuilding"] {
            wanted[name] = try await app.configuration.entry(directory: app.path(name)).change {
                var entry = try #require($0)
                entry.pausedSince = since
                if name == "moving" {
                    // Its request was written before the program was killed, and stays.
                    let place = entry.place
                    entry.remote.prefix = "q"
                    entry.origin = GraphOrigin(
                        .move, from: place, to: entry.place, device: .random())
                }
                let after = entry
                entry.recoveries = [RecoveryMark(name == "moving" ? .move : .rebuild)]
                $0 = entry
                return after
            }
        }

        let before = try app.entry("untouched")
        await app.service.finishInterrupted().value
        for (name, entry) in wanted { #expect(try app.entry(name) == entry) }
        #expect(try app.entry("untouched") == before)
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
        await app.service.finishInterrupted().value
        #expect(try app.entry("good")?.isStopped == false)
        #expect(try app.configuration.load().graphs.first { $0.directory == gone }?.graph.isStopped == true)
    }
}

extension LogStore {
    fileprivate func pins() throws -> Int64 {
        try db.row("SELECT count(*) FROM blob_want WHERE pinned & 2")!.int(0)
    }

    fileprivate func statements(toPinSince last: PinnedFiles) async throws -> Int {
        let before = db.statementsRun
        _ = try await pinArrivals(since: last)
        return db.statementsRun - before
    }
}
