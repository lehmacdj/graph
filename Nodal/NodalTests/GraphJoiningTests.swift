//
//  GraphJoiningTests.swift
//  NodalTests
//
//  Created by Devin Lehmacher on 12/27/26.
//

import Foundation
import GraphEncryption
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
        #expect(Set(joining.found.map(\.graph)) == Set(ids))

        let first = FoundGraph(ids[0], at: remote)
        joining.path.append(.graph(first))
        func join(_ name: String, _ code: String) async {
            joining.join(first, as: name, in: parent, code: code)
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
        #expect(state.line([]).hasPrefix("Getting the graph"))
        try await whileSyncing(context) { try await store.historyProgress() == nil }
    }

    /// The key and the credentials came from iCloud Keychain.
    @Test func joinsWithNothingTyped() async throws {
        let (store, code) = try await syncedGraph("one")
        let found = FoundGraph(
            try await store.graphID(),
            at: RemoteOptions(endpoint: "https://e.example", bucket: "b", prefix: "p"))
        let keys = InMemoryGraphKeyStore(), credentials = InMemoryCredentialStore()
        await keys.add(GraphKeys(graph: found.graph, key: try GraphKey(code: code)))
        var context = context("here", keys)
        context.credentials = credentials
        let files = remote
        context.bucket = { remote, credentials in
            _ = try credentials()
            guard remote.bucket == "b" else {
                throw ObjectStoreError.http(status: 403, code: "AccessDenied", message: nil, request: "GET x")
            }
            return try files.objectStore(credentials: credentials)
        }
        let joining = GraphJoining(context: context) { nil }
        await joining.lookInKnownBuckets()
        #expect(joining.known?.isEmpty == true)

        for bucket in ["b", "closed"] {
            credentials.save(
                S3Credentials(accessKeyID: "id", secretAccessKey: "hush"),
                for: BucketID(endpoint: found.remote.endpoint, bucket: bucket))
        }
        await joining.lookInKnownBuckets()
        #expect(joining.known?.map(\.graphs) == [[found], nil])
        #expect(joining.known?.first?.problem == nil)
        #expect(joining.known?.last?.problem?.contains("AccessDenied") == true)

        let name = AppGraphs.unusedName(for: found.remote, in: parent)
        #expect(name == "p")
        joining.join(found, as: name, in: parent, code: "")
        await joining.task?.value
        let directory = AppGraphs.url(named: "p", in: parent)
        #expect(joining.joined == .init(directory: directory, note: nil), "\(joining.problem ?? "")")
        #expect(AppGraphs.unusedName(for: found.remote, in: parent) == "p 2")
    }

    @Test func aSlowBucketHoldsUpNoOther() async throws {
        let slow = SlowBucket(), other = InMemoryObjectStore()
        var context = context("here")
        for bucket in ["a", "b"] {
            try context.credentials.save(
                S3Credentials(accessKeyID: "id", secretAccessKey: "hush"),
                for: BucketID(endpoint: "https://e.example", bucket: bucket))
        }
        context.bucket = { remote, _ -> any ObjectStore in remote.bucket == "a" ? slow : other }
        let joining = GraphJoining(context: context) { nil }
        let look = Task { await joining.lookInKnownBuckets() }
        try await eventually("the other one") { joining.known?.last?.graphs == [] }
        #expect(joining.known?.map(\.graphs) == [nil, []])
        await slow.gate.open()
        await look.value
        #expect(joining.known?.map(\.graphs) == [[], []])
    }

    /// The user went back while the bucket was asked. It accepts the credentials, but too late.
    @Test func goingBackStopsTheLook() async throws {
        let slow = SlowBucket()
        var context = context("here")
        context.bucket = { _, _ in slow }
        let joining = GraphJoining(context: context) { nil }
        joining.path = [.storage]
        joining.look(
            in: RemoteOptions(endpoint: "https://e.example", bucket: "b", prefix: ""),
            CredentialsEntry(accessKeyID: "id", secret: "hush"))
        try await eventually("it asks") { await slow.gate.asked == 1 }
        joining.path = []
        await slow.gate.open()
        await joining.task?.value
        #expect(joining.path == [] && joining.problem == nil && !joining.isWorking)
        #expect(try context.credentials.buckets().isEmpty)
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
        joining.join(FoundGraph(graph, at: remote), as: "x", in: folders[0], code: code)
        await joining.task?.value
        #expect(joining.problem?.contains("(target-in-icloud)") == true)
        #expect(joining.joined == nil && AppGraphs.list(in: folders[0]) == [])
        joining.join(FoundGraph(graph, at: remote), as: "x", in: folders[1], code: code)
        await joining.task?.value
        let note = joining.joined?.note
        #expect(note?.contains("(protected-folder)") == true)
        #expect(note?.hasSuffix("\n\nTurned it on") == true)
    }

    /// The directory was configured before, in a way that this version can't read, and paused.
    @Test func saysWhatAnUnreadableEntryHad() async throws {
        let (store, code) = try await syncedGraph("one")
        let context = context("here")
        let directory = AppGraphs.url(named: "x", in: parent)
        let file = context.configuration.url
        try FileManager.default.createDirectory(
            at: file.deletingLastPathComponent(), withIntermediateDirectories: true)
        let entry = ["directory": directory.path, "pausedSince": "2026-12-01T00:00:00Z"]
        try JSONSerialization.data(withJSONObject: ["graphs": [entry]]).write(to: file)
        let joining = GraphJoining(context: context) { nil }
        joining.join(
            FoundGraph(try await store.graphID(), at: remote), as: "x", in: parent, code: code)
        await joining.task?.value
        #expect(joining.problem == nil)
        #expect(joining.joined?.note?.contains("(stop-lost)") == true)
    }

    /// The form with the address stays, so that it can be corrected.
    @Test func looksAgainAfterAWrongAddress() async throws {
        try await FileSystemObjectStore(directory: root.appending(path: "remote/b")).create()
        let joining = GraphJoining(context: context("here")) { nil }
        var wrong = remote
        wrong.bucket = "c"
        joining.look(in: wrong, CredentialsEntry())
        await joining.task?.value
        #expect(joining.path == [])
        #expect(joining.problem == """
            There is no bucket in \(root.path)/remote/c, or it is a copy without the file .lock. Check the \
            endpoint and the bucket, or connect the drive that it is on, and try again (bucket-folder-missing)
            """)
        #expect(!FileManager.default.fileExists(atPath: root.appending(path: "remote/c").path))
        joining.look(in: remote, CredentialsEntry())
        await joining.task?.value
        #expect(joining.path == [.graphs] && joining.problem == nil)
    }

    @Test func forgetsAProblemInAnotherStep() async throws {
        try await FileSystemObjectStore(directory: root.appending(path: "remote/b")).create()
        let joining = GraphJoining(context: context("here")) { nil }
        joining.look(in: remote, CredentialsEntry())
        await joining.task?.value
        #expect(joining.found == [] && joining.path == [.graphs])
        joining.join(FoundGraph(.random(), at: remote), as: "x", in: parent, code: "")
        await joining.task?.value
        #expect(joining.problem?.contains("(graph-not-found)") == true)
        joining.path = []
        #expect(joining.problem == nil)
        joining.look(in: RemoteOptions(endpoint: "ftp://x", bucket: "b", prefix: ""), CredentialsEntry())
        await joining.task?.value
        #expect(joining.problem?.contains("(invalid-endpoint)") == true)
        #expect(joining.path == [])
    }

    /// There are no sync settings before there is a graph.
    @Test func asksForCredentialsWhereTheirFieldsAre() async throws {
        let joining = GraphJoining(context: context("here")) { nil }
        joining.look(in: RemoteOptions(endpoint: "https://e.example", bucket: "b", prefix: ""), CredentialsEntry())
        await joining.task?.value
        #expect(joining.problem == "No credentials for bucket b are stored on this device. If another of your "
            + "devices has them, iCloud Keychain brings them. Otherwise enter them under “Credentials” "
            + "(no-credentials)")
    }

    @Test func saysWhyNothingIsFound() async throws {
        try await FileSystemObjectStore(directory: root.appending(path: "remote/b")).create()
        let joining = GraphJoining(context: context("here")) { nil }
        for (prefix, text) in [
            ("p", "There are no graphs here. Check the bucket and the prefix."),
            ("a.", "There are no graphs here. Perhaps it is the prefix: its part \"a.\" ends with a dot, "
                + "which some object storage leaves out. Check in the bucket how it is spelled there."),
        ] {
            var place = remote
            place.prefix = prefix
            joining.look(in: place, CredentialsEntry())
            await joining.task?.value
            #expect(joining.path == [.graphs] && joining.found == [] && joining.problem == nil)
            #expect(joining.nothingFound == text)
            joining.path = []
        }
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
        joining.join(FoundGraph(try await store.graphID(), at: remote), as: "x", in: parent, code: code)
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

    /// One whose name begins with a dot would be there, and in no list.
    @Test func refusesANameThatNoListShows() throws {
        #expect(throws: AppGraphs.InvalidName.self) {
            try AppGraphs.validated(" .notes", in: parent)
        }
        #expect(try AppGraphs.validated(" my.notes ", in: parent)
            == AppGraphs.url(named: "my.notes", in: parent))
    }
}
