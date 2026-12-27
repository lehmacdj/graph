//
//  GraphJoiningTests.swift
//  NodalTests
//
//  Created by Devin Lehmacher on 12/27/26.
//

import Foundation
import GraphLogStore
import GraphStore
import GraphSync
@testable import Nodal
import SyncService
import Testing

/// Never with the real Keychain. The join itself is tested in GraphKit (GraphJoinTests).
@MainActor
@Suite struct GraphJoiningTests {
    let root = FileManager.default.temporaryDirectory
        .appending(path: "GraphJoiningTests-\(UUID().uuidString)", directoryHint: .isDirectory)
    private var parent: URL { root.appending(path: "here", directoryHint: .isDirectory) }
    private var remote: RemoteOptions {
        RemoteOptions(endpoint: root.appending(path: "remote").absoluteString, bucket: "b", prefix: "p")
    }

    private func context(_ name: String, _ keys: InMemoryGraphKeyStore = .init()) -> ServiceContext {
        ServiceContext(
            configuration: ConfigurationFile(url: root.appending(path: "\(name)/config.json")),
            workingDirectory: root, keys: keys, credentials: InMemoryCredentialStore())
    }

    private func whileSyncing(_ context: ServiceContext, _ body: () async throws -> Bool) async throws {
        let service = EmbeddedService(
            configuration: context.configuration, keys: context.keys, credentials: context.credentials,
            options: .app, deviceName: { "test" }, program: "test")
        service.start()
        let end = ContinuousClock.now + .seconds(20)
        while try await !body(), ContinuousClock.now < end { try await Task.sleep(for: .milliseconds(20)) }
        #expect(try await body())
        await service.stop().value
    }

    /// A graph that another device syncs, and its key code.
    private func syncedGraph(_ name: String) async throws -> (store: LogStore, code: String) {
        let context = context("there")
        let store = try await LogGraphRepository.createGraph(
            at: root.appending(path: "there/\(name)", directoryHint: .isDirectory), options: .app)
        let actions = GraphActions(store, context)
        try await actions.configure(remote)
        try await whileSyncing(context) { try await store.unsentChanges().count == 0 }
        return (store, try await actions.keyCode())
    }

    @Test func joinsByTheKeyCode() async throws {
        let (one, code) = try await syncedGraph("one")
        let (two, wrong) = try await syncedGraph("two")
        let ids = [try await one.graphID(), try await two.graphID()]
        var starts = 0
        let context = context("here")
        let joining = GraphJoining(context: context) {
            starts += 1
            return "Turned it on"
        }
        joining.look(in: remote, CredentialsEntry())
        #expect(joining.isWorking)
        await joining.task?.value
        #expect(joining.path == [.graphs])
        #expect(Set(joining.found) == Set(ids))

        joining.path.append(.graph(ids[0]))
        func join(_ name: String, _ code: String) async {
            joining.join(ids[0], as: name, in: parent, code: code)
            await joining.task?.value
        }
        await join("a/b", "")
        #expect(joining.problem?.contains("can't be the name of a graph") == true)
        #expect(!joining.isKeyMissing)
        await join("notes", "")
        #expect(joining.problem?.contains("(key-not-here)") == true)
        #expect(joining.isKeyMissing)
        await join("notes", wrong)
        #expect(joining.problem?.contains("(wrong-graph-key)") == true)
        #expect(joining.isKeyMissing)
        #expect(AppGraphs.list(in: parent) == [])
        #expect(joining.joined == nil && starts == 0)

        await join(" notes ", code)
        let directory = AppGraphs.url(named: "notes", in: parent)
        #expect(joining.problem == nil)
        #expect(joining.joined == .init(directory: directory, note: "Turned it on"))
        #expect(AppGraphs.list(in: parent).map(\.lastPathComponent) == ["notes"])

        // the app was closed before the history was read
        let store = try LogStore(at: directory, options: .app)
        #expect(try await store.historyProgress() != nil)
        let entry = try context.configuration.load().graph(directory: directory.path)
        let state = try await GraphSyncState(of: store, entry?.graph)
        #expect(state.summary()?.hasPrefix("Reading the history: 0") == true)
        try await whileSyncing(context) { try await store.historyProgress() == nil }
    }

    @Test func storesOnlyAcceptedCredentials() async throws {
        let remote = RemoteOptions(endpoint: "https://localhost:1", bucket: "b", prefix: "p")
        let account = BucketID(endpoint: remote.endpoint, bucket: remote.bucket)
        let store = InMemoryCredentialStore(), bucket = InMemoryObjectStore()
        let old = S3Credentials(accessKeyID: "old", secretAccessKey: "good")
        store.save(old, for: account)
        var context = context("here")
        context.credentials = store
        context.bucket = { _, credentials in
            guard try credentials().secretAccessKey == "good" else {
                throw ObjectStoreError.http(
                    status: 403, code: "SignatureDoesNotMatch", message: nil, request: "GET b")
            }
            return bucket
        }
        let joining = GraphJoining(context: context) { nil }
        joining.look(in: remote, CredentialsEntry(accessKeyID: "new", secret: "hush"))
        await joining.task?.value
        #expect(joining.problem?.contains("403") == true && joining.problem?.contains("hush") == false)
        #expect(joining.path == [])
        #expect(store.load(for: account) == old)
        joining.look(in: remote, CredentialsEntry(accessKeyID: "new", secret: "good"))
        await joining.task?.value
        #expect(joining.path == [.graphs])
        #expect(store.load(for: account)?.accessKeyID == "new")
    }

    @Test func looksAtThePlace() async throws {
        let (store, code) = try await syncedGraph("one")
        let graph = try await store.graphID()
        var context = context("here")
        context.places = GraphPlaces(home: root)
        let folders = ["Library/Mobile Documents", "Documents"].map { root.appending(path: $0) }
        for folder in folders {
            try FileManager.default.createDirectory(at: folder, withIntermediateDirectories: true)
        }
        let joining = GraphJoining(context: context) { "Turned it on" }
        joining.look(in: remote, CredentialsEntry())
        await joining.task?.value
        joining.join(graph, as: "x", in: folders[0], code: code)
        await joining.task?.value
        #expect(joining.problem?.contains("(target-in-icloud)") == true)
        #expect(joining.joined == nil && AppGraphs.list(in: folders[0]) == [])
        joining.join(graph, as: "x", in: folders[1], code: code)
        await joining.task?.value
        let note = joining.joined?.note
        #expect(note?.contains("(protected-folder)") == true)
        #expect(note?.hasSuffix("\n\nTurned it on") == true)
    }

    @Test func forgetsAProblemInAnotherStep() async throws {
        let joining = GraphJoining(context: context("here")) { nil }
        joining.look(in: remote, CredentialsEntry())
        await joining.task?.value
        #expect(joining.found == [] && joining.path == [.graphs])
        joining.join(.random(), as: "x", in: parent, code: "")
        await joining.task?.value
        #expect(joining.problem?.contains("(graph-not-found)") == true)
        joining.path = []
        #expect(joining.problem == nil)
        joining.look(in: RemoteOptions(endpoint: "ftp://x", bucket: "b", prefix: ""), CredentialsEntry())
        await joining.task?.value
        #expect(joining.problem?.contains("(invalid-endpoint)") == true)
        #expect(joining.path == [])
    }

    @Test func canBeStopped() async throws {
        let (store, code) = try await syncedGraph("one")
        let joining = GraphJoining(context: context("here")) { nil }
        joining.look(in: remote, CredentialsEntry())
        joining.stop()
        await joining.task?.value
        #expect(joining.path == [] && joining.problem == nil && !joining.isWorking)
        joining.look(in: remote, CredentialsEntry())
        await joining.task?.value
        joining.join(try await store.graphID(), as: "x", in: parent, code: code)
        joining.stop()
        await joining.task?.value
        #expect(joining.joined == nil && joining.problem == nil && !joining.isWorking)
        #expect(AppGraphs.list(in: parent) == [])
    }

    /// What an interrupted creation leaves isn't shown as a graph, and its name can be used.
    @Test func listsOnlyGraphs() async throws {
        let left = AppGraphs.url(named: "left", in: parent)
        try FileManager.default.createDirectory(at: left, withIntermediateDirectories: true)
        try Data().write(to: left.appending(path: "graph.sqlite3"))
        #expect(LogStore.isGraph(left))
        #expect(AppGraphs.list(in: parent) == [])
        _ = try await LogGraphRepository.createGraph(at: left, options: .app)
        #expect(AppGraphs.list(in: parent).map(\.lastPathComponent) == ["left"])
    }
}
