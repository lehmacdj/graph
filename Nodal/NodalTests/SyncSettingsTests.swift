//
//  SyncSettingsTests.swift
//  NodalTests
//
//  Created by Devin Lehmacher on 12/27/26.
//

import CSQLite
import Foundation
import GraphEncryption
@testable import GraphLogStore
import GraphStore
import GraphSync
import LocalAuthentication
@testable import Nodal
import SwiftUI
@testable import SyncService
import Synchronization
import Testing

/// A bucket that lists its objects only once its gate is open, also for a request that was cancelled.
struct SlowBucket: ObjectStore {
    actor Gate {
        private(set) var asked = 0
        private var isOpen = false
        private var waiting: [CheckedContinuation<Void, Never>] = []

        func pass() async {
            asked += 1
            if !isOpen { await withCheckedContinuation { waiting.append($0) } }
        }

        func open() {
            isOpen = true
            waiting.forEach { $0.resume() }
            waiting = []
        }
    }

    let gate = Gate()
    var objects: any ObjectStore = InMemoryObjectStore()

    func put(
        _ key: String, _ content: ObjectContent, if condition: WriteCondition,
        onProgress: @escaping @Sendable (Int64) -> Void
    ) async throws -> WriteResult {
        try await objects.put(key, content, if: condition, onProgress: onProgress)
    }
    func get(_ key: String, unless known: ETag?, limit: Int64?) async throws -> ReadResult {
        try await objects.get(key, unless: known, limit: limit)
    }
    func get(_ key: String, range: Range<Int64>, of etag: ETag) async throws -> RangeResult {
        try await objects.get(key, range: range, of: etag)
    }
    func head(_ key: String) async throws -> ObjectInfo? { try await objects.head(key) }
    func delete(_ key: String) async throws { try await objects.delete(key) }
    func list(
        prefix: String, delimiter: String?, startAfter: String?, continuationToken: String?, maxKeys: Int?
    ) async throws -> ListPage {
        await gate.pass()
        return try await objects.list(
            prefix: prefix, delimiter: delimiter, startAfter: startAfter,
            continuationToken: continuationToken, maxKeys: maxKeys)
    }
}

/// Never with the real Keychain.
@MainActor
@Suite struct SyncSettingsTests {
    let root = FileManager.default.temporaryDirectory
        .appending(path: "SyncSettingsTests-\(UUID().uuidString)", directoryHint: .isDirectory)
    let keys = InMemoryGraphKeyStore()
    let credentials = InMemoryCredentialStore()

    private var context: ServiceContext {
        ServiceContext(
            configuration: ConfigurationFile(url: root.appending(path: "service/config.json")),
            workingDirectory: root, keys: keys, credentials: credentials)
    }
    private var remote: RemoteOptions {
        RemoteOptions(endpoint: root.appending(path: "remote").absoluteString, bucket: "b", prefix: "p")
    }

    private func graph(_ name: String) async throws -> LogStore {
        try await LogGraphRepository.createGraph(
            at: root.appending(path: name, directoryHint: .isDirectory), options: .app)
    }

    private func settings(
        _ store: LogStore, onNewGraph: @escaping @MainActor @Sendable (URL) -> Void = { _ in }
    ) async -> SyncSettings {
        let settings = SyncSettings(store: store, context: context, onNewGraph: onNewGraph)
        await settings.load().value
        return settings
    }

    /// Waits for its end.
    private func end(_ settings: SyncSettings) async throws -> SyncAction.Phase {
        let action = try #require(settings.action)
        await action.task?.value
        return action.phase
    }

    /// - Parameter other: in place of `context`.
    private func whileSyncing(
        in other: ServiceContext? = nil, _ body: () async throws -> Void
    ) async throws {
        var context = other ?? context
        context.storeOptions = .app
        context.deviceName = { "test" }
        context.program = "test"
        let service = EmbeddedService(context: context)
        service.start()
        do {
            try await body()
        } catch {
            await service.stop().value
            throw error
        }
        await service.stop().value
    }

    // MARK: Looking into the bucket

    @Test func looks() async throws {
        let store = try await graph("g")
        let settings = await settings(store)
        settings.configure(remote)
        #expect(try await end(settings) == .done)
        await settings.lookNow()?.value
        #expect(settings.lookProblem?.contains("(sync-service-not-running)") == true)
        try await whileSyncing {
            try await eventually("it looks") { try await store.syncState().lastLook != nil }
            let before = try await store.syncState().now
            await settings.lookNow()?.value
            #expect(settings.lookProblem == nil && !settings.isLooking)
            #expect(try await store.syncState().lastLook ?? 0 >= before)
        }
    }

    /// Only the lock is held here, since an engine could look by itself meanwhile.
    @Test func looksOnReturn() async throws {
        let store = try await graph("g")
        let settings = await settings(store)
        settings.configure(remote)
        #expect(try await end(settings) == .done)
        let lock = try await EngineLock.tryAcquire(graph: store.directory)
        // whoever comes back now sees that it has looked
        try await store.recordLook(began: try await store.syncState().now)
        await settings.lookOnReturn()?.value
        #expect(try await store.syncState().lookRequested == nil)
        // and somebody who comes back later doesn't
        try await store.recordLook(began: 0)
        await settings.lookOnReturn()?.value
        #expect(try await store.syncState().lookRequested != nil)
        #expect(settings.lookOnReturn() == nil)
        withExtendedLifetime(lock) {}
    }

    /// Nobody waits for it any longer, so its end changes nothing.
    @Test(arguments: [false, true]) func stopsWaitingForALook(isReopened: Bool) async throws {
        let store = try await graph("g")
        let settings = await settings(store)
        settings.configure(remote)
        #expect(try await end(settings) == .done)
        let lock = try await EngineLock.tryAcquire(graph: store.directory)
        let look = try #require(settings.lookNow())
        #expect(settings.isLooking && settings.lookNow() == nil)
        try await eventually("it is asked for") { try await store.syncState().lookRequested != nil }
        if isReopened {
            settings.use(try LogStore(at: store.directory, options: .app))
        } else {
            settings.stopLooking()
        }
        #expect(!settings.isLooking)
        await look.value
        #expect(settings.lookProblem == nil && !settings.isLooking)
        withExtendedLifetime(lock) {}
    }

    /// The app can be in the background while a merge ends.
    @Test func goesOnWithTheGraphThatWasOpenedAgain() async throws {
        let store = try await graph("g")
        let settings = await settings(store)
        settings.configure(remote)
        #expect(try await end(settings) == .done)
        settings.status.isInBackground = true
        let id = try await store.graphID()
        try context.configuration.change { [remote] in
            $0.set(GraphConfiguration(
                directory: store.directory.path,
                ConfiguredGraph(id, remote: remote, pausedSince: .now)))
        }
        settings.use(try LogStore(at: store.directory, options: .app))
        #expect(settings.status.isInBackground)
        try await eventually("what is stored now") { settings.details.loaded?.isStopped == true }
    }

    /// Holds up the first reading of a graph's settings until `goOn`.
    private final class SlowCredentials: CredentialStore {
        let (reads, read) = AsyncStream.makeStream(of: Void.self)
        private let gate = DispatchSemaphore(value: 0)
        private let isFirst = Mutex(true)

        func goOn() { gate.signal() }
        func accessKeyID(for bucket: BucketID) throws -> String? {
            let isHeldUp = isFirst.withLock { isFirst in
                defer { isFirst = false }
                return isFirst
            }
            if isHeldUp {
                read.yield()
                gate.wait()
            }
            return nil
        }
        func load(for bucket: BucketID) throws -> S3Credentials? { nil }
        func save(_ credentials: S3Credentials, for bucket: BucketID) throws {}
        func buckets() throws -> [BucketID] { [] }
    }

    /// What was read before the change doesn't stay on the screen.
    @Test func readsAgainWhatChangesMeanwhile() async throws {
        let far = RemoteOptions(endpoint: "https://localhost:1", bucket: "b", prefix: "p")
        let store = try await graph("g"), id = try await store.graphID(), slow = SlowCredentials()
        var context = context
        context.credentials = slow
        func configure(pausedSince: Date?) throws {
            try context.configuration.change {
                $0.set(GraphConfiguration(
                    directory: store.directory.path,
                    ConfiguredGraph(id, remote: far, pausedSince: pausedSince)))
            }
        }
        try configure(pausedSince: nil)
        let settings = SyncSettings(store: store, context: context, onNewGraph: { _ in })
        let reading = settings.load()
        for await _ in slow.reads { break }
        try configure(pausedSince: .now)
        settings.load()
        slow.goOn()
        await reading.value
        #expect(settings.details.loaded?.isStopped == true)
    }

    /// Another window that comes to the front is none of its business.
    @Test func noticesItsOwnWindow() throws {
        let scene = try #require(UIApplication.shared.connectedScenes.first as? UIWindowScene)
        var count = 0
        let marker = WindowObserver.Marker()
        marker.cameToFront = { count += 1 }
        let windows = [UIWindow(windowScene: scene), UIWindow(windowScene: scene)]
        func comeToFront(_ window: UIWindow) {
            NotificationCenter.default.post(name: UIWindow.didBecomeKeyNotification, object: window)
        }
        windows[0].addSubview(marker)
        comeToFront(windows[1])
        #expect(count == 0)
        comeToFront(windows[0])
        #expect(count == 1)
        windows[1].addSubview(marker)
        comeToFront(windows[0])
        #expect(count == 1)
        comeToFront(windows[1])
        #expect(count == 2)
    }

    // MARK: Actions

    @Test func enablesSync() async throws {
        let settings = await settings(try await graph("g"))
        #expect(settings.details.loaded?.isSynced == false)
        settings.configure(remote)
        #expect(try await end(settings) == .done)
        #expect(settings.action?.offersKeyCode == true)
        #expect(settings.action?.lines.contains("Switched “g” from local to synced") == true)
        let details = try #require(settings.details.loaded)
        #expect(details.isSynced)
        #expect(details.remote == remote)

        let key = try GraphKey(code: try await settings.keyCode())
        #expect(GraphKeys(graph: details.state.graph, key: key).id == details.state.key)

        // it is offered only once
        settings.configure(remote)
        #expect(settings.action?.offersKeyCode == false)
        #expect(try await end(settings) == .done)
    }

    @Test func offersToRejoinWhereAnErrorNamesIt() async throws {
        let store = try await graph("g")
        let settings = await settings(store)
        settings.configure(remote)
        #expect(try await end(settings) == .done)
        #expect(!settings.offersRejoining)
        try await store.setLastErrors(["\(LogStoreError.positionsUsedUp)"])
        try await eventually("it is offered") { settings.offersRejoining }
    }

    /// Only when the graph begins to sync, and only if it does.
    @Test func turnsOnTheServiceToo() async throws {
        var starts = 0
        let settings = SyncSettings(store: try await graph("g"), context: context) { _ in } startService: {
            starts += 1
            return "Turned it on"
        }
        await settings.load().value
        settings.configure(RemoteOptions(endpoint: "ftp://x", bucket: "b", prefix: ""))
        guard case .failed = try await end(settings) else {
            Issue.record("\(String(describing: settings.action?.phase))")
            return
        }
        #expect(starts == 0)
        settings.configure(remote)
        #expect(try await end(settings) == .done)
        #expect(settings.action?.lines.last == "Turned it on")
        settings.configure(remote)
        #expect(try await end(settings) == .done)
        #expect(starts == 1)
    }

    /// Before it tries the credentials, which that bucket could accept.
    @Test func refusesAPrefix() async throws {
        let settings = await settings(try await graph("g"))
        let remote = RemoteOptions(endpoint: "https://localhost:1", bucket: "b", prefix: "a.")
        let entry = CredentialsEntry(accessKeyID: "id", secret: "hush")
        settings.configure(remote, entry)
        guard case .failed(let text) = try await end(settings) else {
            Issue.record("it went on")
            return
        }
        #expect(text.contains("its part \"a.\" ends with a dot"), "\(text)")
        #expect(text.hasSuffix("(invalid-prefix)"), "\(text)")
    }

    @Test func asksBeforeItGoesOn() async throws {
        let settings = await settings(try await graph("g"))
        settings.configure(remote)
        _ = try await end(settings)

        settings.keepAllFiles(true)
        let refused = try #require(settings.action)
        try await eventually("the question") {
            refused.phase == .asking("This device has every file of “g”", choices: ["Go on"])
        }
        refused.reply(nil)
        #expect(try await end(settings) == .declined)
        #expect(settings.details.loaded?.keepsAllFiles == false)

        settings.keepAllFiles(true)
        let agreed = try #require(settings.action)
        try await eventually("the question") { agreed.phase != .running }
        agreed.reply(0)
        #expect(try await end(settings) == .done)
        #expect(settings.details.loaded?.keepsAllFiles == true)
    }

    /// The files wait for Wi-Fi unless the user lets them load at once.
    @Test func asksOnMobileData() async throws {
        let store = try await graph("g")
        let content = try store.content(Data(repeating: 1, count: 1_500_000))
        try await store.edit { _ = try $0.setData(content, of: $0.createNode()) }
        let hash = try #require(content.hash)
        var context = context
        context.conditions = { AsyncStream { $0.yield(.init(isMetered: true)) } }
        // A directory needs no connection, so it stands in for a bucket that does.
        context.bucket = { [remote] in try remote.objectStore(credentials: $1) }
        let settings = SyncSettings(store: store, context: context) { _ in }
        settings.configure(RemoteOptions(endpoint: "https://e.example", bucket: "b", prefix: "p"))
        #expect(try await end(settings) == .done)
        try await whileSyncing(in: context) {
            try await eventually("the first sync") { try await !store.syncState().isFirstSyncPending }
            try await eventually("everything is sent") { try await store.unsentChanges().count == 0 }
        }
        try FileManager.default.removeItem(at: store.blobs.url(for: hash))

        func asked() async throws -> SyncAction {
            settings.keepAllFiles(true)
            let action = try #require(settings.action)
            try await eventually("the question") { action.phase != .running }
            guard case .asking(let text, let choices) = action.phase else {
                Issue.record("\(action.phase)")
                return action
            }
            #expect(text.hasPrefix("To be downloaded: 1 file (1.5 MB)\nThis device is on mobile data"))
            #expect(choices == ["Wait for Wi-Fi", "Load over mobile data now"])
            return action
        }
        try await asked().reply(nil)
        #expect(try await end(settings) == .declined)
        #expect(settings.details.loaded?.keepsAllFiles == false)

        try await whileSyncing(in: context) {
            try await asked().reply(0)
            #expect(try await end(settings) == .done)
            try await eventually("it waits") { settings.status.state?.activity.waitingForWiFi == 1 }
            #expect(settings.statusLine.hasSuffix(". 1 file waits for Wi-Fi"))
            #expect(settings.indicator == .upToDate)
            #expect(!store.blobs.contains(hash))

            try await asked().reply(1)
            #expect(try await end(settings) == .done)
            try await eventually("it has come") { store.blobs.contains(hash) }
            try await eventually("none waits") { settings.status.state?.activity.isEmpty == true }
        }
    }

    @Test func explainsFirst() async throws {
        let settings = await settings(try await graph("g"))
        settings.repair()
        let action = try #require(settings.action)
        #expect(action.phase == .explained)
        #expect(action.explanation?.isEmpty == false)
        action.start(action.choices[0])
        guard case .failed(let text) = try await end(settings) else {
            Issue.record("\(action.phase)")
            return
        }
        #expect(text == "The graph isn't synced with a bucket. “Enable sync” in the sync settings syncs it "
            + "(not-synced)")
    }

    /// Every window leaves it then, and nothing of it is left for a new graph with its name.
    @Test func removesAGraph() async throws {
        let store = try await graph("g")
        let directory = store.directory
        let opened = try await GraphSessions.shared.repository(for: directory)
        let settings = await settings(store)
        settings.removeFromThisDevice()
        let action = try #require(settings.action)
        try await eventually("the question") { action.phase != .running }
        #expect(action.phase == .askingForName(
            "g isn't synced, so this may be the only copy of it. If you go on, it is deleted for good.", name: "g",
            others: []))
        action.reply(name: "G")
        action.reply(name: "")
        #expect(!action.phase.isEnd && action.phase != .running)
        #expect(LogStore.isGraph(directory))
        action.reply(name: " g ")
        #expect(try await end(settings) == .done)
        #expect(!FileManager.default.fileExists(atPath: directory.path))
        #expect(GraphSessions.shared.removal?.directory == directory.standardizedFileURL)
        #expect(GraphSessions.shared.removal?.text == "g is removed from this device")
        GraphSessions.shared.forgetRemoval()

        _ = try await graph("g")
        #expect(try await GraphSessions.shared.repository(for: directory) !== opened)
    }

    /// To type the name isn't one of the other choices, which come before it.
    @Test(arguments: [NameAnswer.other(1), .name, nil])
    func answersWithTheNameOrAnotherChoice(answer: NameAnswer?) async throws {
        let settings = await settings(try await graph("g")), given = Mutex<[NameAnswer?]>([])
        let action = SyncAction("Test", in: settings, choices: [.init(label: "Go on") { actions in
            let answer = await actions.context.confirmByName!("Sure?", "g", ["Send", "Wait"])
            given.withLock { $0.append(answer) }
        }])
        settings.action = action
        action.start(action.choices[0])
        try await eventually("the question") { action.phase != .running }
        #expect(action.phase == .askingForName("Sure?", name: "g", others: ["Send", "Wait"]))
        switch answer {
        case .other(let i): action.reply(i)
        case .name: action.reply(name: "g")
        case nil: action.reply(nil)
        }
        #expect(try await end(settings) == .done)
        #expect(given.withLock { $0 } == [answer])
    }

    /// An iPhone sends only while the app is open, so the end says that.
    @Test func staysUntilItsLargeFilesAreSent() async throws {
        let store = try await graph("g")
        var context = context
        context.conditions = { AsyncStream { $0.yield(.init(isMetered: true)) } }
        // A directory needs no connection, so it stands in for a bucket that does.
        context.bucket = { [remote] in try remote.objectStore(credentials: $1) }
        let settings = SyncSettings(store: store, context: context) { _ in }
        settings.configure(RemoteOptions(endpoint: "https://e.example", bucket: "b", prefix: "p"))
        #expect(try await end(settings) == .done)
        try await whileSyncing(in: context) {
            try await eventually("the first sync") { try await store.syncStatus().isEverythingSent }
            let film = try store.content(Data(repeating: 1, count: 25_000_000))
            try await store.edit { _ = try $0.setData(film, of: $0.createNode()) }
            await settings.load().value
            settings.removeFromThisDevice()
            let action = try #require(settings.action)
            action.start(action.choices[0])
            try await eventually("the question") { action.phase != .running }
            guard case .askingForName(let text, _, let others) = action.phase else {
                Issue.record("\(action.phase)")
                return
            }
            #expect(text.hasPrefix("1 change is only on this device, and waits for Wi-Fi because of 1 large "
                + "file (25 MB). "))
            #expect(others == ["Send over mobile data, then remove", "Wait for Wi-Fi"])
            action.reply(1)
            #expect(try await end(settings) == .interrupted("g stays on this device. Its large files are sent once "
                + "this device is on Wi-Fi while Nodal is open. After that, g can be removed"))
        }
        #expect(LogStore.isGraph(store.directory))
    }

    /// As on a Mac, with a stand-in for the Trash.
    @Test func movesAGraphToTheTrash() async throws {
        let store = try await graph("g"), place = root.appending(path: "trash")
        let directory = store.directory
        var context = context
        context.trash = Trash(check: { _ in }, move: {
            try FileManager.default.moveItem(at: $0, to: place)
            return place
        })
        let settings = SyncSettings(store: store, context: context, onNewGraph: { _ in })
        settings.configure(remote)
        #expect(try await end(settings) == .done)
        try await whileSyncing {
            try await eventually("the first sync") { try await !store.syncState().isFirstSyncPending }
            await settings.load().value
            settings.removeFromThisDevice()
            let action = try #require(settings.action)
            #expect(action.explanation?.hasPrefix("Everything that isn't sent yet goes to \(remote.remote) first. "
                + "Then g goes to the Trash, with all that is in its folder. The bucket keeps it") == true)
            #expect(action.explanation?.contains(
                "No other device syncs this graph. Once the Trash is emptied, only the bucket has it") == true)
            action.start(action.choices[0])
            #expect(try await end(settings) == .done)
        }
        #expect(GraphSessions.shared.removal?.directory == directory.standardizedFileURL)
        #expect(GraphSessions.shared.removal?.text.hasPrefix(
            "g is removed from this device. Its folder is in the Trash now: \(place.path). The bucket keeps") == true)
        GraphSessions.shared.forgetRemoval()
        #expect(LogStore.isGraph(place) && !LogStore.isGraph(directory))
    }

    /// What is said first depends on who else has the graph.
    @Test func explainsARemoval() async throws {
        let store = try await graph("g")
        let settings = await settings(store)
        settings.configure(remote)
        #expect(try await end(settings) == .done)
        try await whileSyncing {
            try await eventually("the first sync") { try await !store.syncState().isFirstSyncPending }
        }
        await settings.load().value
        settings.removeFromThisDevice()
        let action = try #require(settings.action)
        #expect(action.phase == .explained && action.offersKeyCodeFirst)
        #expect(action.explanation?.hasPrefix("Everything that isn't sent yet goes to \(remote.remote) first. ") == true)
        #expect(action.explanation?.hasSuffix("Save its code first.") == true)
        #expect(action.explanation?.contains("your other devices") == false)
        #expect(action.choices.map(\.label) == ["Remove from this device"])
        #expect(LogStore.isGraph(store.directory))

        settings.action = nil
        // Nothing is sent any more.
        try await whileSyncing { try await GraphActions(store, context).retireThis(isForced: false) }
        await settings.load().value
        settings.removeFromThisDevice()
        let retired = try #require(settings.action?.explanation)
        #expect(retired.hasPrefix("This device is retired, so nothing more is sent to \(remote.remote). "))
        #expect(!retired.contains("first. Then"))
    }

    /// Without the key, or before the first sync has ended, it can't promise what it can't do.
    @Test func explainsARemovalWithoutTheKey() async throws {
        let (store, _) = try await graphWithoutKey()
        let settings = await settings(store)
        settings.removeFromThisDevice()
        let asking = try #require(settings.action)
        try await eventually("the question") { asking.phase != .running }
        #expect(asking.phase == .askingForName(
            "Nothing of g has been sent to the bucket, so this may be the only copy of it. If you go on, it is "
                + "deleted for good.", name: "g", others: []))
        asking.reply(nil)
        #expect(try await end(settings) == .declined)

        try await store.endFirstSync()
        await settings.load().value
        settings.removeFromThisDevice()
        let action = try #require(settings.action)
        #expect(action.phase == .explained && !action.offersKeyCodeFirst)
        #expect(action.explanation?.hasSuffix(
            "This device doesn't have the key. Make sure first that you have its code.") == true)
    }

    /// The button's name is that of the app.
    @Test func refusesToRemoveADamagedGraph() async throws {
        let store = try await graph("g")
        let settings = await settings(store)
        settings.configure(remote)
        #expect(try await end(settings) == .done)
        var db: OpaquePointer?
        try #require(sqlite3_open(store.directory.appending(path: "graph.sqlite3").path, &db) == SQLITE_OK)
        try #require(sqlite3_exec(db, "ALTER TABLE change RENAME TO gone", nil, nil, nil) == SQLITE_OK)
        sqlite3_close(db)
        await settings.load().value
        settings.removeFromThisDevice()
        let action = try #require(settings.action)
        if action.phase == .explained { action.start(action.choices[0]) }
        guard case .failed(let text) = try await end(settings) else {
            Issue.record("\(action.phase)")
            return
        }
        #expect(text.hasPrefix("g wasn't removed. Its database can't be read, so nobody can tell what is only on "
            + "this device: "), "\(text)")
        #expect(text.contains("“Rebuild this graph”") && text.hasSuffix("After that it can be removed"), "\(text)")
        #expect(LogStore.isGraph(store.directory))
    }

    @Test func pausesAndResumes() async throws {
        let settings = await settings(try await graph("g"))
        settings.configure(remote)
        _ = try await end(settings)
        settings.pause()
        #expect(try await end(settings) == .done)
        #expect(settings.details.loaded?.isStopped == true)
        settings.resume()
        #expect(try await end(settings) == .done)
        #expect(settings.details.loaded?.isStopped == false)
    }

    @Test func canStopWaiting() async throws {
        let store = try await graph("g")
        let settings = await settings(store)
        settings.configure(remote)
        _ = try await end(settings)
        // an engine that doesn't end
        let engine = try await EngineLock.acquire(graph: store.directory)
        defer { withExtendedLifetime(engine) {} }
        settings.pause()
        let action = try #require(settings.action)
        try await eventually("the pause") {
            try context.configuration.load().graph(directory: store.directory.path)?.isPaused == true
        }
        #expect(action.phase == .running)
        action.stop()
        guard case .interrupted(let text) = try await end(settings) else {
            Issue.record("\(action.phase)")
            return
        }
        #expect(text == "Interrupted. The graph stays paused (interrupted)")
    }

    /// Repairing the bucket comes first, and the page says so with its own names.
    @Test func doesNotRetireWhileTheBucketLacksChanges() async throws {
        let store = try await graph("g")
        let settings = await settings(store)
        settings.configure(remote)
        #expect(try await end(settings) == .done)
        try await whileSyncing {
            try await eventually("the first sync") { try await !store.syncState().isFirstSyncPending }
            try await eventually("the upload") { try await store.syncStatus().unsent == 0 }
            var missing = MissingChanges()
            (missing.changes, missing.count) = (RangeSet(1..<2), 1)
            try await store.recordListing(missing: missing, needsUpgrade: false)
            settings.retireThisDevice()
            let action = try #require(settings.action)
            #expect(action.explanation?.contains("If the bucket lacks any of them, repair it first") == true)
            action.start(action.choices[0])
            guard case .failed(let text) = try await end(settings) else {
                Issue.record("\(action.phase)")
                return
            }
            #expect(text == "This device wasn't retired, since the bucket lacks 1 change that this device "
                + "holds, maybe as the only one. “Repair the bucket” in the sync settings sends what the "
                + "bucket lacks. With “Retire without sending” it is retired without that (changes-missing)")
            #expect(try await !store.syncState().isRetired)
            #expect(!settings.offersRejoining)

            settings.retireThisDevice()
            let forced = try #require(settings.action)
            forced.start(
                try #require(forced.choices.first { $0.label == "Retire without sending" }))
            #expect(try await end(settings) == .done, "\(forced.lines)")
            #expect(try await store.syncState().isRetired)
            #expect(settings.offersRejoining)
        }
    }

    /// As when its window is closed: nobody can answer or stop it any more.
    @Test func endsWithItsScreen() async throws {
        let store = try await graph("g")
        let settings = await settings(store)
        settings.configure(remote)
        _ = try await end(settings)
        let window = try await makeWindow()
        func show(_ action: SyncAction) async throws {
            window.rootViewController = UIHostingController(
                rootView: SyncActionScreen(settings: settings, action: action))
            window.isHidden = false
            try await Task.sleep(for: .milliseconds(500))
        }
        func close() { window.rootViewController = UIViewController() }
        defer { window.isHidden = true }

        settings.keepAllFiles(true)
        let asking = try #require(settings.action)
        try await eventually("the question") { asking.phase != .running }
        try await show(asking)
        close()
        try await eventually("the answer") { asking.phase == .declined }

        // an engine that doesn't answer
        let engine = try await EngineLock.acquire(graph: store.directory)
        defer { withExtendedLifetime(engine) {} }
        settings.retireThisDevice()
        let waiting = try #require(settings.action)
        waiting.start(waiting.choices[0])
        try await show(waiting)
        #expect(waiting.phase == .running)
        close()
        try await eventually("the end") { waiting.phase.isEnd }
        guard case .interrupted = waiting.phase else {
            Issue.record("\(waiting.phase)")
            return
        }
    }

    @Test func mergesAndOpensAgain() async throws {
        let target = try await graph("target"), source = try await graph("source")
        let first = await settings(target)
        first.configure(remote)
        #expect(try await end(first) == .done)
        try await whileSyncing {
            try await eventually("the first sync") { try await !target.syncState().isFirstSyncPending }
            var opened: [URL] = []
            let settings = await settings(source) { opened.append($0) }
            let id = try await target.graphID()
            settings.merge(into: id, at: remote)
            let action = try #require(settings.action)
            try await eventually("the question") { action.phase != .running }
            guard case .asking(let question, _) = action.phase else {
                Issue.record("\(action.phase)")
                return
            }
            #expect(question.contains("This can't be undone"))
            #expect(opened == [])
            action.reply(0)
            #expect(try await end(settings) == .done, "\(action.lines)")
            try await eventually("opening it again") { opened == [source.directory] }
            #expect(settings.details.loaded?.state.graph == id)
            // the action stays on the screen
            settings.use(try LogStore(at: source.directory, options: .app))
            #expect(settings.action === action)
        }
    }

    /// iCloud Keychain hasn't brought the key of the graph to merge into.
    @Test func mergesByTheKeyCode() async throws {
        let target = try await graph("target"), source = try await graph("source")
        let first = await settings(target)
        first.configure(remote)
        #expect(try await end(first) == .done)
        try await whileSyncing {
            try await eventually("the first sync") { try await !target.syncState().isFirstSyncPending }
            let id = try await target.graphID(), code = try await first.keyCode()
            let key = GraphKeys(graph: id, key: try GraphKey(code: code))
            await keys.set(nil, graph: id, id: key.id)
            let settings = await settings(source)
            #expect(settings.targetWithoutKey == nil)
            for (entered, problem) in [
                ("", "(key-not-here)"), (try GraphKey.random().code, "(wrong-graph-key)"),
                (code + "0", "(invalid-key-code)"),
            ] {
                settings.merge(into: id, at: remote, code: entered)
                guard case .failed(let text) = try await end(settings) else {
                    Issue.record("it went on")
                    continue
                }
                #expect(text.contains(problem))
                #expect(settings.targetWithoutKey == FoundGraph(id, at: remote))
                #expect(await keys.items(of: id) == [:])
            }
            settings.merge(into: id, at: remote, code: code)
            let action = try #require(settings.action)
            var shown = ""
            dump(action, to: &shown)
            #expect(!shown.contains(code))
            try await eventually("the question") { action.phase != .running }
            action.reply(0)
            #expect(try await end(settings) == .done, "\(action.lines) \(action.phase)")
            #expect(try await source.graphID() == id)
            #expect(await keys.items(of: id) == [key.id: key.key.bytes])
        }
    }

    /// The merge is done after the action has ended, or while another program asked for it. The screen
    /// of the settings needn't be shown.
    @Test func opensAgainOnceTheGraphIsAnother() async throws {
        let target = try await graph("target"), source = try await graph("source")
        let first = await settings(target)
        first.configure(remote)
        #expect(try await end(first) == .done)
        try await whileSyncing {
            try await eventually("the first sync") { try await !target.syncState().isFirstSyncPending }
        }
        var opened: [URL] = []
        let settings = SyncSettings(store: source, context: context) { opened.append($0) }
        try await eventually("the first state") { settings.status.state != nil }
        var agreeing = context
        agreeing.confirm = { _, _ in 0 }
        try await GraphActions(source, agreeing).merge(into: try await target.graphID(), remote: remote)
        #expect(opened == [])
        // the next engine does it
        try await whileSyncing {
            try await eventually("the merge") { try await source.graphID() == target.graphID() }
            try await eventually("opening it again") { opened == [source.directory] }
        }
        settings.use(try LogStore(at: source.directory, options: .app))
        try await eventually("the state of what was opened") { settings.status.state != nil }
        #expect(opened == [source.directory])
    }

    /// Such as with two taps before the screen of the first one is there.
    @Test func beginsOneActionAtATime() async throws {
        let settings = await settings(try await graph("g"))
        settings.configure(remote)
        _ = try await end(settings)
        settings.keepAllFiles(true)
        let first = try #require(settings.action)
        settings.pause()
        #expect(settings.action === first)
        try await eventually("the question") { first.phase != .running }
        settings.keepAllFiles(false)
        #expect(settings.action === first)
        first.reply(nil)
        #expect(try await end(settings) == .declined)
        #expect(settings.details.loaded?.isStopped == false)
        settings.pause()
        #expect(settings.action !== first)
        #expect(try await end(settings) == .done)
    }

    /// Nobody waits for it any more, so nobody would answer.
    @Test func asksNothingAfterItWasStopped() async throws {
        let store = try await graph("g"), remote = remote
        try context.configuration.change {
            $0.set(GraphConfiguration(
                directory: store.directory.path, ConfiguredGraph(.random(), remote: remote)))
        }
        func action() async -> SyncAction {
            SyncAction("Enable sync", in: await settings(store), choices: [
                .init(label: "") { try await $0.add(remote) },
            ])
        }
        let asking = await action()
        asking.start(asking.choices[0])
        try await eventually("the question") {
            if case .asking = asking.phase { true } else { false }
        }
        asking.reply(nil)
        let stopped = await action()
        stopped.start(stopped.choices[0])
        stopped.stop()
        try await eventually("the end") { stopped.phase == .declined }
    }

    @Test func saysThatItWaitsForTheConfiguration() async throws {
        let settings = await settings(try await graph("g"))
        settings.configure(remote)
        _ = try await end(settings)
        let (isHeld, holds) = AsyncStream.makeStream(of: Void.self)
        let end = DispatchSemaphore(value: 0)
        let configuration = context.configuration
        Thread.detachNewThread {
            try? configuration.change { _ in
                holds.yield()
                end.wait()
            }
        }
        for await _ in isHeld { break }
        settings.pause()
        let action = try #require(settings.action)
        try await eventually("what it waits for") {
            action.progress == "Waiting until another program has changed the configuration…"
        }
        end.signal()
        #expect(try await self.end(settings) == .done)
    }

    @Test func opensAGraphAgain() async throws {
        let store = try await graph("g")
        let sessions = GraphSessions()
        let first = try await sessions.repository(for: store.directory)
        #expect(try await sessions.repository(for: store.directory) === first)
        // two windows at once
        let others = GraphSessions()
        async let one = others.repository(for: store.directory)
        async let two = others.repository(for: store.directory)
        #expect(try await one === two)
        let opening = sessions.opening(of: store.directory)
        sessions.reopen(store.directory)
        #expect(sessions.opening(of: store.directory) != opening)
        #expect(try await sessions.repository(for: store.directory) !== first)
    }

    // MARK: Damaged graphs

    /// Changes the graph's file, given the first pages of its indexes of edges.
    private func damage(_ store: LogStore, _ change: (inout Data, [Int]) -> Void) throws {
        let file = store.directory.appending(path: "graph.sqlite3")
        var db: OpaquePointer?, statement: OpaquePointer?, roots: [Int] = []
        try #require(sqlite3_open(file.path, &db) == SQLITE_OK)
        try #require(sqlite3_exec(db, "PRAGMA wal_checkpoint(TRUNCATE)", nil, nil, nil) == SQLITE_OK)
        let sql = "SELECT rootpage FROM sqlite_schema WHERE type = 'index' AND name LIKE 'edge%'"
        try #require(sqlite3_prepare_v2(db, sql, -1, &statement, nil) == SQLITE_OK)
        while sqlite3_step(statement) == SQLITE_ROW { roots.append(Int(sqlite3_column_int64(statement, 0))) }
        sqlite3_finalize(statement)
        sqlite3_close(db)
        #expect(roots.count == 3)
        var bytes = try Data(contentsOf: file)
        change(&bytes, roots)
        try bytes.write(to: file)
    }

    /// Makes the entries of a page of each index unreadable, but leaves the page's own fields, so that
    /// SQLite can still empty the index.
    private func damageEntries(_ bytes: inout Data, _ roots: [Int]) {
        func number(_ offset: Int, _ count: Int) -> Int {
            bytes[offset..<offset + count].reduce(0) { $0 << 8 | Int($1) }
        }
        let size = number(16, 2)
        for root in roots {
            var start = (root - 1) * size
            // down to a page without others below it
            while bytes[start] == 2 { start = (number(start + 8, 4) - 1) * size }
            // a text that is longer than its entry
            for offset in start + number(start + 5, 2)..<start + size { bytes[offset] = 15 }
        }
    }

    @Test func rebuildsAGraphThatDamageKeepsFromOpening() async throws {
        try damage(try await graph("g"), damageEntries)
        let url = root.appending(path: "g", directoryHint: .isDirectory)
        let sessions = GraphSessions()
        let failure = try #require(await #expect(throws: (any Error).self) {
            _ = try await sessions.repository(for: url)
        })
        let (store, error) = RootScreen.recovery(
            of: url, from: failure, configuration: context.configuration)
        #expect("\(error)".contains("(sqlite-error 11"), "\(error)")
        let settings = await settings(try #require(store))
        #expect(settings.indicator != .needsHelp)
        settings.openingProblem = "\(error)"
        #expect(settings.indicator == .needsHelp)
        #expect(settings.statusLine == "The graph can't be opened")
        settings.rebuild()
        let action = try #require(settings.action)
        #expect(action.phase == .explained)
        action.start(action.choices[0])
        #expect(try await end(settings) == .done, "\(action.lines)")
        _ = try await sessions.repository(for: url)
    }

    @Test func saysWhatIsLeftOfAGraphWhoseDatabaseCannotBeOpened() async throws {
        let store = try await graph("g")
        try damage(store) { bytes, _ in bytes.replaceSubrange(0..<100, with: Data(repeating: 0x5A, count: 100)) }
        let (none, error) = RootScreen.recovery(
            of: store.directory, from: GraphStoreError.notAGraph(store.directory),
            configuration: context.configuration)
        #expect(none == nil)
        #expect("\(error)".hasPrefix("The graph can't be opened. Keep the graph “g”. "), "\(error)")
        #expect("\(error)".contains("(sqlite-error 26"), "\(error)")
        #expect(!"\(error)".contains("“Join a synced graph…”"))
    }

    // MARK: Secrets

    @Test func keepsNoSecret() async throws {
        let store = try await graph("g"), objects = InMemoryObjectStore()
        var context = context
        context.bucket = { _, credentials in
            _ = try credentials()
            return objects
        }
        let settings = SyncSettings(store: store, context: context, onNewGraph: { _ in }) { nil }
        await settings.load().value
        let bucket = RemoteOptions(endpoint: "https://localhost:1", bucket: "b", prefix: "p")
        #expect(CredentialsFields.state(bucket, savedID: try settings.accessKeyID(for: bucket))
            == "Not set: enter the access key id and secret of your bucket")
        settings.save(CredentialsEntry(accessKeyID: "me", secret: ""), for: bucket)
        await settings.saving?.value
        #expect(settings.savingProblem?.contains("(empty-secret)") == true)
        settings.save(CredentialsEntry(accessKeyID: "me", secret: "hush"), for: bucket)
        await settings.saving?.value
        #expect(settings.savingProblem == nil)
        #expect(credentials.load(for: BucketID(endpoint: "https://localhost:1", bucket: "b"))?
            .secretAccessKey == "hush")
        #expect(CredentialsFields.state(bucket, savedID: try settings.accessKeyID(for: bucket))
            == "Saved for me; leave empty to keep them")
        settings.configure(bucket)
        #expect(try await end(settings) == .done)
        #expect(settings.details.loaded?.accessKeyID == "me")
        // what was entered is in them
        #expect(settings.action?.choices.isEmpty == true)
        settings.save(CredentialsEntry(accessKeyID: "another", secret: "hush"), for: bucket)
        try await eventually("the new id") { settings.details.loaded?.accessKeyID == "another" }
        var shown = ""
        dump(settings.details, to: &shown)
        dump(settings.action?.lines, to: &shown)
        #expect(!shown.contains("hush"))
    }

    /// All of the user's devices get what is stored.
    @Test func beginsOnlyWithAcceptedCredentials() async throws {
        let remote = RemoteOptions(endpoint: "https://localhost:1", bucket: "b", prefix: "p")
        let account = BucketID(endpoint: remote.endpoint, bucket: remote.bucket)
        let old = S3Credentials(accessKeyID: "old", secretAccessKey: "good")
        credentials.save(old, for: account)
        let bucket = InMemoryObjectStore()
        var context = context
        context.bucket = { _, credentials in
            guard try credentials().secretAccessKey == "good" else {
                throw ObjectStoreError.http(
                    status: 403, code: "SignatureDoesNotMatch", message: nil, request: "GET b")
            }
            return bucket
        }
        let settings = SyncSettings(store: try await graph("g"), context: context, onNewGraph: { _ in }) { nil }
        await settings.load().value
        let wrong = CredentialsEntry(accessKeyID: "new", secret: "hush")
        for begin in [
            { settings.configure(remote, wrong) }, { settings.merge(into: .random(), at: remote, wrong) },
        ] {
            begin()
            guard case .failed(let text) = try await end(settings) else {
                Issue.record("it went on")
                continue
            }
            #expect(text.contains("403") && !text.contains("hush"))
            #expect(credentials.load(for: account) == old)
            #expect(settings.details.loaded?.isSynced == false)
        }
        settings.save(wrong, for: remote)
        await settings.saving?.value
        #expect(settings.savingProblem?.contains("403") == true)
        #expect(credentials.load(for: account) == old)
        settings.configure(remote, CredentialsEntry(accessKeyID: "new", secret: "good"))
        #expect(try await end(settings) == .done)
        #expect(credentials.load(for: account)?.accessKeyID == "new")
        #expect(settings.details.loaded?.isSynced == true)
    }

    /// The app went to the background while the bucket was asked. It accepts them, but too late.
    @Test func hiddenScreenStoresNoCredentials() async throws {
        let remote = RemoteOptions(endpoint: "https://localhost:1", bucket: "b", prefix: "p")
        let bucket = SlowBucket()
        var context = context
        context.bucket = { _, _ in bucket }
        let store = try await graph("g")
        let graph = try await store.graphID()
        try context.configuration.change {
            $0.set(GraphConfiguration(directory: store.directory.path, ConfiguredGraph(graph, remote: remote)))
        }
        let settings = SyncSettings(store: store, context: context)
        await settings.load().value
        settings.save(CredentialsEntry(accessKeyID: "new", secret: "good"), for: remote)
        try await eventually("it asks") { await bucket.gate.asked == 1 }
        #expect(settings.isSaving)
        let phase = Phase()
        let screen = SyncScreen(settings: settings).environment(\.dynamicTypeSize, .xSmall)
        try await showing(InPhase(phase: phase, content: screen)) { window in
            _ = try await field("Secret access key", in: window)
            #expect(settings.saving?.isCancelled == false)
            phase.value = .background
            try await eventually("it stops") { settings.saving?.isCancelled == true }
        }
        await bucket.gate.open()
        await settings.saving?.value
        #expect(!settings.isSaving && settings.savingProblem == nil)
        #expect(credentials.buckets().isEmpty)
    }

    /// A graph that was synced and has no entry any more still has its bucket, and its region.
    @Test func findsTheRegionWithoutAnEntry() async throws {
        let store = try await graph("g")
        let key = GraphKeys(graph: try await store.graphID(), key: try .random())
        await keys.add(key)
        _ = try await store.switchToSynced(
            with: SyncRemote(endpoint: "https://s3.eu-west-1.amazonaws.com", bucket: "b", prefix: "p"),
            key: key.id)
        #expect(await settings(store).details.loaded?.remote?.region == "eu-west-1")
    }

    @Test func asksAzureOnlyForASAS() {
        let azure = RemoteOptions(
            endpoint: "https://account.blob.core.windows.net", bucket: "c", prefix: "")
        #expect(CredentialsFields.state(azure, savedID: nil).contains("(SAS)"))
    }

    /// What was entered for a bucket stays while another one is entered, whose fields differ.
    @Test func leavesOutCredentialsThatNoFieldShows() {
        let s3 = RemoteOptions(endpoint: "https://e", bucket: "b", prefix: "")
        let azure = RemoteOptions(
            endpoint: "https://account.blob.core.windows.net", bucket: "c", prefix: "")
        let file = RemoteOptions(endpoint: "file:///b", bucket: "b", prefix: "")
        let id = CredentialsEntry(accessKeyID: "me"), secret = CredentialsEntry(secret: "hush")
        #expect(!id.isEmpty(for: s3) && !secret.isEmpty(for: s3))
        #expect(id.isEmpty(for: azure) && !secret.isEmpty(for: azure))
        #expect(id.isEmpty(for: file) && secret.isEmpty(for: file))
    }

    @Test func saysWhyStoredCredentialsCannotBeRead() async throws {
        struct Locked: Error {}
        struct Store: CredentialStore {
            func load(for bucket: BucketID) throws -> S3Credentials? { throw Locked() }
            func accessKeyID(for bucket: BucketID) throws -> String? { throw Locked() }
            func save(_ credentials: S3Credentials, for bucket: BucketID) throws { throw Locked() }
            func buckets() throws -> [BucketID] { throw Locked() }
        }
        var context = context
        context.credentials = Store()
        let store = try await graph("g"), id = try await store.graphID()
        let remote = RemoteOptions(endpoint: "https://e", bucket: "b", prefix: "")
        try context.configuration.change {
            $0.set(GraphConfiguration(
                directory: store.directory.path, ConfiguredGraph(id, remote: remote)))
        }
        let settings = SyncSettings(store: store, context: context)
        #expect(throws: Locked.self) { try settings.accessKeyID(for: remote) }
        await settings.load().value
        #expect(settings.details.loaded?.credentialsProblem?.contains("Locked") == true)
    }

    @Test func showsTheKeyCodeOnlyToTheOwner() async {
        struct Refused: Error {}
        var reads = 0
        func read() -> String {
            reads += 1
            return "the code"
        }
        let refused = KeyCode(read: read) { throw Refused() }
        await refused.show()
        #expect(refused.code == nil)
        #expect(refused.problem != nil)

        let cancelled = KeyCode(read: read) { throw LAError(.userCancel) }
        await cancelled.show()
        #expect(cancelled.code == nil)
        #expect(cancelled.problem == nil)
        #expect(reads == 0)

        let key = KeyCode(read: read) {}
        await key.show()
        #expect(key.code == "the code")
        key.hide()
        #expect(key.code == nil)
    }

    /// All that is lost with the key: files, and changes too.
    @Test func saysWhatIsLostWithTheKey() {
        for lost in ["every file that no device holds", "every change that only the bucket has"] {
            #expect(KeyCodeScreen.advice.contains(lost))
        }
    }

    @Test func marksACopiedKeyCodeAsSecret() {
        defer { UIPasteboard.general.items = [] }
        KeyCodeScreen.copy("the code")
        #expect(UIPasteboard.general.string == "the code")
        #expect(UIPasteboard.general.contains(pasteboardTypes: ["org.nspasteboard.ConcealedType"]))
    }

    // MARK: Entering secrets

    /// A graph that is synced here and whose key only another device has, and its key code.
    private func graphWithoutKey() async throws -> (LogStore, code: String) {
        let store = try await graph("g")
        let key = GraphKeys(graph: try await store.graphID(), key: try .random())
        _ = try await store.switchToSynced(with: remote.remote, key: key.id)
        try await store.addNotice(.keyNeeded, "this device doesn't have the graph's key yet (key-needed)")
        return (store, key.key.code)
    }

    @Test func takesTheKeyCode() async throws {
        let (store, code) = try await graphWithoutKey()
        let settings = await settings(store)
        #expect(settings.details.loaded?.isKeyNeeded == true)
        var shown = ""
        for (entered, problem) in [
            (try GraphKey.random().code, "(wrong-graph-key)"), (code + "0", "it has 59 letters and digits"),
        ] {
            settings.enterKeyCode(entered)
            guard case .failed(let text) = try await end(settings) else {
                Issue.record("it was taken")
                continue
            }
            #expect(text.contains(problem))
            dump(settings.action, to: &shown)
            #expect(!shown.contains(entered))
            #expect(settings.details.loaded?.isKeyNeeded == true)
        }
        settings.enterKeyCode(code)
        #expect(try await end(settings) == .done)
        dump(settings.action, to: &shown)
        dump(settings.details, to: &shown)
        #expect(!shown.contains(code))
        // also before the engine has reached the bucket
        #expect(try await store.notices().count == 1)
        #expect(settings.details.loaded?.isKeyNeeded == false)
        #expect(try await settings.keyCode() == code)
    }

    /// Without those of the rows that a form keeps hidden, to use them again.
    private func textFields(in view: UIView) -> [UITextField] {
        if view.isHidden { return [] }
        return (view as? UITextField).map { [$0] } ?? view.subviews.flatMap(textFields)
    }

    /// The size of an iPhone SE, the smallest screen that the app runs on.
    private static let smallest = CGSize(width: 375, height: 667)

    /// Shows a view in a window until `body` ends.
    /// - Parameter size: that of the screen if nil.
    private func showing(
        _ view: some View, size: CGSize? = nil, _ body: (UIWindow) async throws -> Void
    ) async throws {
        let window = try await makeWindow(size: size)
        window.rootViewController = UIHostingController(rootView: view)
        window.makeKeyAndVisible()
        defer { window.isHidden = true }
        try await body(window)
    }

    /// A copied code can have line breaks, which a field with one line mustn't take for its end.
    @Test func aSecretFieldTakesAPastedCode() async throws {
        let key = try GraphKey.random()
        var (text, submissions) = ("", 0)
        let field = SecretField(title: "Key code", text: Binding(get: { text }, set: { text = $0 }))
            .onSubmit { submissions += 1 }
        try await showing(field) { window in
            try await eventually("the field") { !textFields(in: window).isEmpty }
            let field = try #require(textFields(in: window).first)
            #expect(field.isSecureTextEntry)
            #expect(field.becomeFirstResponder())
            defer { UIPasteboard.general.items = [] }
            for separator in ["-\n", "-\r\n", " ", "\u{2028}", "\n\n"] {
                UIPasteboard.general.setItems(
                    [["public.utf8-plain-text": key.code.replacing("-", with: separator) + "\n"]],
                    options: [.localOnly: true])
                field.selectAll(nil)
                field.paste(nil)
                try await eventually("the pasted code") { !text.isEmpty }
                #expect((try? GraphKey(code: text)) == key, "with \(Array(separator.utf8))")
                #expect(submissions == 0)
                field.selectAll(nil)
                field.deleteBackward()
                try await eventually("an empty field") { text.isEmpty }
            }
        }
    }

    /// The field with this placeholder, wherever the form has to be scrolled to for it. A form has only the
    /// rows near those that show, so this goes through it by half a screen at a time, and from its end to its
    /// start.
    private func field(_ title: String, in window: UIWindow) async throws -> UITextField {
        func scroll(_ view: UIView) {
            if let view = view as? UIScrollView {
                let insets = view.adjustedContentInset
                let end = max(-insets.top, view.contentSize.height + insets.bottom - view.bounds.height)
                let offset = view.contentOffset.y
                view.contentOffset.y = offset < end ? min(offset + view.bounds.height / 2, end) : -insets.top
            }
            view.subviews.forEach(scroll)
        }
        var others: Set<String> = []
        let end = ContinuousClock.now + .seconds(20)
        repeat {
            let fields = textFields(in: window)
            if let found = fields.first(where: { $0.placeholder == title }) { return found }
            others.formUnion(fields.compactMap(\.placeholder))
            scroll(window)
            try await Task.sleep(for: .milliseconds(20))
        } while ContinuousClock.now < end
        throw TimedOut(description: """
            timed out waiting for the field “\(title)” in \(window.bounds.size), which has \(others.sorted())
            """)
    }

    /// Whether the app is in the foreground, for a view in a test.
    @Observable final class Phase { var value = ScenePhase.active }

    private struct InPhase<Content: View>: View {
        let phase: Phase
        let content: Content
        var body: some View { content.environment(\.scenePhase, phase.value) }
    }

    /// Each field that takes a secret is the system's for passwords, and is empty after the app was in the
    /// background.
    @Test func secretsAreEnteredInSecureFields() async throws {
        let (store, _) = try await graphWithoutKey()
        let far = RemoteOptions(endpoint: "https://localhost:1", bucket: "b", prefix: "p")
        let graphID = try await store.graphID()
        try context.configuration.change {
            $0.set(GraphConfiguration(
                directory: store.directory.path, ConfiguredGraph(graphID, remote: far, pausedSince: .now)))
        }
        let settings = await settings(store)

        // the list of a graph's devices, sealed with a key that nobody has
        let (bucket, graph) = (root.appending(path: "sealed/b"), GraphID.random())
        try await FileSystemObjectStore(directory: bucket).create()
        try (Data("gso".utf8) + [1, 6] + Data(repeating: 7, count: 112))
            .write(to: bucket.appending(path: "\(graph.hex)%2Fdevices%2Fv1%2Fdirectory"))
        let joining = GraphJoining(context: context) { nil }
        joining.look(
            in: RemoteOptions(
                endpoint: root.appending(path: "sealed").absoluteString, bucket: "b", prefix: ""),
            CredentialsEntry())
        await joining.task?.value
        let found = FoundGraph(graph, at: joining.remote)
        joining.path.append(.graph(found))
        joining.join(found, as: "notes", in: root, code: "")
        await joining.task?.value
        #expect(joining.isKeyMissing, "\(joining.problem ?? "no problem")")
        let merging = await self.settings(try await self.graph("other"))
        merging.merge(into: graph, at: joining.remote)
        _ = try await end(merging)
        #expect(merging.targetWithoutKey == found)

        let screens: [(AnyView, String)] = [
            (AnyView(SyncScreen(settings: settings)), "Key code"),
            (AnyView(SyncScreen(settings: settings)), "Secret access key"),
            (AnyView(NavigationStack { BucketForm(settings: settings, purpose: .change, remote: far) }),
                "Secret access key"),
            (AnyView(JoinScreen(joining: GraphJoining(context: context) { nil }, remote: far) { _ in }),
                "Secret access key"),
            (AnyView(JoinScreen(joining: joining) { _ in }), "Key code"),
            (AnyView(NavigationStack {
                BucketForm(settings: merging, purpose: .merge, remote: joining.remote, graphID: graph.hex)
            }), "Key code"),
        ]
        for (index, (screen, title)) in screens.enumerated() {
            let phase = Phase()
            let small = AnyView(screen.environment(\.dynamicTypeSize, .xSmall))
            try await showing(InPhase(phase: phase, content: small), size: Self.smallest) { window in
                let field = try await field(title, in: window)
                #expect(field.isSecureTextEntry)
                #expect(field.becomeFirstResponder())
                field.insertText("hush")
                #expect(field.text == "hush")
                // it stays while the app is only covered, by a question of the system, say
                phase.value = .inactive
                try await Task.sleep(for: .milliseconds(100))
                #expect(field.text == "hush")
                phase.value = .background
                try await eventually("an empty field (\(index))") { field.text == "" }
            }
        }
    }

    @Observable final class Entry {
        var isShown = true
        var text = "hush"
    }

    private struct EntryScreen: View {
        @Bindable var entry: Entry
        var body: some View {
            if entry.isShown {
                SecretField(title: "Secret", text: $entry.text).clearingSecrets { entry.text = "" }
            }
        }
    }

    /// What was entered doesn't wait for the field to come back.
    @Test func secretsGoWithTheirFields() async throws {
        let (store, code) = try await graphWithoutKey()
        let settings = await settings(store)
        let key = GraphKeys(graph: try await store.graphID(), key: try GraphKey(code: code))
        try await showing(SyncScreen(settings: settings).environment(\.dynamicTypeSize, .xSmall)) { window in
            let entered = try await field("Key code", in: window)
            #expect(entered.becomeFirstResponder())
            entered.insertText("hush")
            // the key arrives, and is lost again
            await keys.add(key)
            await settings.load().value
            try await eventually("no field") { textFields(in: window).allSatisfy { $0.placeholder != "Key code" } }
            await keys.set(nil, graph: key.graph, id: key.id)
            await settings.load().value
            #expect(try await field("Key code", in: window).text == "")
        }

        // a screen that closes
        let entry = Entry()
        try await showing(EntryScreen(entry: entry)) { window in
            #expect(try await field("Secret", in: window).text == "hush")
            entry.isShown = false
            try await eventually("nothing left") { entry.text.isEmpty }
        }
    }

    /// The app can leave the foreground while the code is read.
    @Test func showsNoKeyCodeThatWasHidden() async {
        let (hidden, hide) = AsyncStream.makeStream(of: Void.self)
        let (reads, read) = AsyncStream.makeStream(of: Void.self)
        let key = KeyCode {
            read.yield()
            for await _ in hidden { break }
            return "the code"
        } authenticate: {}
        let showing = Task { await key.show() }
        for await _ in reads { break }
        key.hide()
        hide.yield()
        await showing.value
        #expect(key.code == nil)

        // asking the user hides it too
        let asked = KeyCode { "the code" } authenticate: {}
        asked.hide()
        await asked.show()
        #expect(asked.code == "the code")
    }

    // MARK: Forms

    @Test func cleansWhatIsEntered() {
        let cleaned = RemoteOptions(endpoint: " https://e\n", bucket: "b ", prefix: "/a/b/", region: " ").cleaned
        #expect(cleaned == RemoteOptions(endpoint: "https://e", bucket: "b", prefix: "a/b", region: "auto"))
    }

    @Test func takesACopiedGraphID() throws {
        let id = GraphID.random()
        #expect(try GraphID(entered: " \(id.hex)\n") == id)
        #expect(throws: GraphID.Invalid.self) { try GraphID(entered: String(id.hex.dropLast())) }
    }
}
