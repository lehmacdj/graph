//
//  SQLiteGraphRepositoryTests.swift
//  NodalTests
//
//  Created by Devin Lehmacher on 10/21/26.
//

@testable import Nodal
import Foundation
import GraphStore
import GraphSync
import SQLite3
import Synchronization
import SyncService
import Testing

/// GraphStore has a `NID` of its own (text helpers); these tests mean the app's.
private typealias NID = Nodal.NID

/// Every store in these tests is on the same simulated machine, so a second store opened on a
/// directory sees the same copy marker (as the CLI on a Mac does).
private let testOptions = GraphStore.Options(machineID: { Data(repeating: 7, count: 16) })

private func temporaryGraphDirectory(_ name: String = "graph") -> URL {
    FileManager.default.temporaryDirectory
        .appending(path: "SQLiteGraphRepositoryTests-\(UUID().uuidString)")
        .appending(path: name)
}

private func makeRepository() async throws -> SQLiteGraphRepository {
    let store = try await SQLiteGraphRepository.createGraph(at: temporaryGraphDirectory(), options: testOptions)
    return await SQLiteGraphRepository(store: store)
}

private func edge(_ source: NID, _ label: String, _ sink: NID) -> GraphEdge {
    GraphEdge(source: source.representation, label: label, sink: sink.representation)
}

struct TimedOut: Error, CustomStringConvertible {
    let description: String
}

/// Records the values of an `updates(computeValue:)` sequence so a test can wait for one.
private final class Recorder<T: Sendable>: Sendable {
    private let stream: AsyncThrowingStream<T, any Error>
    private let task: Task<Void, Never>

    init(_ repository: SQLiteGraphRepository, computeValue: @escaping ComputeValueClosure<T>) async {
        let (stream, continuation) = AsyncThrowingStream<T, any Error>.makeStream()
        self.stream = stream
        let updates = await repository.updates(computeValue: computeValue)
        task = Task {
            do {
                for try await value in updates {
                    continuation.yield(value)
                }
                continuation.finish()
            } catch {
                continuation.finish(throwing: error)
            }
        }
    }

    deinit {
        task.cancel()
    }

    /// The next value (from now on) that satisfies `predicate`.
    func value(
        _ description: String,
        timeout: Duration = .seconds(10),
        where predicate: @escaping @Sendable (T) -> Bool
    ) async throws -> T {
        try await withThrowingTaskGroup(of: T?.self) { [stream] group in
            group.addTask {
                for try await value in stream where predicate(value) {
                    return value
                }
                return nil
            }
            group.addTask {
                try await Task.sleep(for: timeout)
                throw TimedOut(description: "timed out waiting for \(description)")
            }
            defer { group.cancelAll() }
            guard let value = try await group.next() ?? nil else {
                throw TimedOut(description: "updates ended while waiting for \(description)")
            }
            return value
        }
    }
}

private func outgoing(of nid: NID) -> ComputeValueClosure<[EdgeLabel: Set<NID>]> {
    { dependencyManager in try dependencyManager.fetch(nid: nid, dataNeed: .dataNotNeeded).outgoing }
}

private func incoming(of nid: NID) -> ComputeValueClosure<[EdgeLabel: Set<NID>]> {
    { dependencyManager in try dependencyManager.fetch(nid: nid, dataNeed: .dataNotNeeded).incoming }
}

private func data(of nid: NID, _ dataNeed: DataNeed) -> ComputeValueClosure<UntypedDataValue> {
    { dependencyManager in try dependencyManager.fetch(nid: nid, untypedDataNeed: dataNeed).data }
}

private extension UntypedDataValue {
    /// The URL of the data, for a `.needDataEvenIfRemote` value.
    var neededDataURL: URL? {
        if case .data(let data) = self { data.url } else { nil }
    }
}

@Test func newGraphsHaveTheSystemNodes() async throws {
    let repository = try await makeRepository()
    let tags = try await repository.store.incomingEdges(of: NID.tags.representation)
    #expect(tags == [edge(NID.systemNode, "tags", NID.tags)])
}

@Test func updatesFollowWritesInThisProcess() async throws {
    let repository = try await makeRepository()
    let a = try await repository.createNewNode()
    let b = try await repository.createNewNode()
    let recorder = await Recorder(repository, computeValue: outgoing(of: a))
    _ = try await recorder.value("no edges") { $0.isEmpty }

    try await repository.insertEdge(from: a, to: b, via: "link")
    _ = try await recorder.value("the inserted edge") { $0 == ["link": [b]] }

    try await repository.deleteEdge(from: a, to: b, via: "link")
    _ = try await recorder.value("no edges after deleting") { $0.isEmpty }
}

/// A second store on the same file is another connection, like the CLI's: its commits reach the
/// repository through the change notification and `data_version`.
@Test func updatesFollowWritesFromAnotherConnection() async throws {
    let repository = try await makeRepository()
    let a = try await repository.createNewNode()
    let b = NID.random()
    let recorder = await Recorder(repository, computeValue: incoming(of: b))
    _ = try await recorder.value("no edges") { $0.isEmpty }

    let other = try await GraphStore.open(at: repository.store.directory, options: testOptions)
    try await other.insertEdge(edge(a, "from the CLI", b))
    _ = try await recorder.value("the other connection's edge") { $0 == ["from the CLI": [a]] }

    try await other.removeEdge(edge(a, "from the CLI", b))
    _ = try await recorder.value("the removal by the other connection") { $0.isEmpty }
}

/// Labels are compared exactly (docs/storage-sync.md, Text is compared exactly): `café` written
/// precomposed and with a combining accent are two edges, each of which can be deleted.
@Test func canonicallyEquivalentLabelsStayApart() async throws {
    let repository = try await makeRepository()
    let a = try await repository.createNewNode()
    let b = try await repository.createNewNode()
    let nfc = "caf\u{e9}"
    let nfd = "cafe\u{301}"
    #expect(NodeTransition(transition: nfc, nid: b) != NodeTransition(transition: nfd, nid: b))
    let recorder = await Recorder(repository, computeValue: outgoing(of: a))
    _ = try await recorder.value("no edges") { $0.isEmpty }
    try await repository.insertEdge(from: a, to: b, via: nfc)
    _ = try await recorder.value("the precomposed edge") { $0.count == 1 }
    try await repository.insertEdge(from: a, to: b, via: nfd)
    _ = try await recorder.value("both edges") { $0.count == 2 }

    try await repository.deleteEdge(from: a, to: b, via: nfd)
    let remaining = try await recorder.value("one edge after deleting") { $0.count == 1 }
    #expect(remaining.keys.first?.text.unicodeScalars.count == 4)
    #expect(try await repository.store.outgoingEdges(of: a.representation) == [edge(a, nfc, b)])

    // A node whose only label changes to an equivalent one is a change.
    try await repository.store.write { tx in
        _ = try tx.removeEdge(edge(a, nfc, b))
        try tx.insertEdge(edge(a, nfd, b))
    }
    _ = try await recorder.value("the decomposed edge instead") {
        $0.keys.first?.text.unicodeScalars.count == 5
    }
    try await repository.deleteEdge(from: a, to: b, via: nfd)
    _ = try await recorder.value("no edges at the end") { $0.isEmpty }
}

@Test func insertingAnEdgeKeepsItsEndpoints() async throws {
    let repository = try await makeRepository()
    let a = NID.random()
    let b = NID.random()
    try await repository.insertEdge(from: a, to: b, via: "x")
    try await repository.deleteEdge(from: a, to: b, via: "x")
    // like node files: the endpoints that the edge created stay when it is removed
    #expect(try await repository.store.nodeExists(a.representation))
    #expect(try await repository.store.nodeExists(b.representation))
    #expect(try await repository.store.edges().contains(edge(a, "x", b)) == false)
}

@Test func deletingANodeRemovesItsEdgesAndData() async throws {
    let repository = try await makeRepository()
    let store = repository.store
    let node = try await repository.createNewNode()
    let child = try await repository.createNewNode()
    let parent = try await repository.createNewNode()
    try await repository.insertEdge(from: node, to: child, via: "child")
    try await repository.insertEdge(from: parent, to: node, via: "parent")
    try await store.setData(Data("content".utf8), for: node.representation)

    let childIncoming = await Recorder(repository, computeValue: incoming(of: child))
    _ = try await childIncoming.value("the edge from the node") { $0 == ["child": [node]] }
    let parentOutgoing = await Recorder(repository, computeValue: outgoing(of: parent))
    _ = try await parentOutgoing.value("the edge to the node") { $0 == ["parent": [node]] }

    try await repository.deleteNode(withId: node)

    _ = try await childIncoming.value("no edge from the deleted node") { $0.isEmpty }
    _ = try await parentOutgoing.value("no edge to the deleted node") { $0.isEmpty }
    #expect(try await store.nodeExists(node.representation) == false)
    #expect(try await store.data(of: node.representation) == nil)
    #expect(try await store.nodeExists(child.representation))
}

@Test func localDataIsAvailableLocally() async throws {
    let repository = try await makeRepository()
    let store = repository.store
    let node = try await repository.createNewNode()
    let availability = await Recorder(repository, computeValue: data(of: node, .needsAvailabilityOnly))
    _ = try await availability.value("no data") {
        if case .availabilityOnly(.noData) = $0 { true } else { false }
    }

    let content = Data("hello".utf8)
    try await store.setData(content, for: node.representation)
    let blobURL = store.blobs.url(for: BlobHash(of: content))
    _ = try await availability.value("the data locally") {
        if case .availabilityOnly(.availableLocally(blobURL)) = $0 { true } else { false }
    }

    let local = await Recorder(repository, computeValue: data(of: node, .wantDataIfLocal))
    _ = try await local.value("the content") {
        if case .dataIfLocal(.localData(let value)) = $0 { value.data == content && value.url == blobURL } else { false }
    }

    try await store.setData(nil, for: node.representation)
    _ = try await local.value("no data after removing it") {
        if case .dataIfLocal(.noData) = $0 { true } else { false }
    }
}

/// Data whose blob was never downloaded is available remotely; needing it anyway wants the blob,
/// and the engine (here a stand-in that holds the engine lock and serves wants) downloading it
/// makes the data arrive.
@Test func remoteDataIsFetchedThroughTheEngine() async throws {
    let directory = temporaryGraphDirectory()
    let store = try await SQLiteGraphRepository.createGraph(at: directory, options: testOptions)
    try await store.enableSync()
    let node = NID.random()
    let content = Data("downloaded".utf8)
    let hash = BlobHash(of: content)
    try await store.setData(content, for: node.representation)
    // as if the data had arrived from another device without its blob
    try FileManager.default.removeItem(at: store.blobs.url(for: hash))
    let repository = await SQLiteGraphRepository(store: store)

    let local = await Recorder(repository, computeValue: data(of: node, .wantDataIfLocal))
    let blobURL = store.blobs.url(for: hash)
    _ = try await local.value("the data remotely") {
        if case .dataIfLocal(.remoteDataExists(blobURL)) = $0 { true } else { false }
    }
    #expect(try await store.blobWant(hash) == nil, "only needing the data wants it")

    let lock = try #require(try await EngineLock.tryAcquire(graph: directory))
    let engine = Task {
        // the stand-in engine: serve wants until cancelled
        while !Task.isCancelled {
            for want in (try? await store.missingWantedBlobs()) ?? [] where want.hash == hash {
                try? await store.storeDownloadedBlob(content, hash: hash)
            }
            try? await Task.sleep(for: .milliseconds(20))
        }
    }
    defer { engine.cancel() }

    let needed = await Recorder(repository, computeValue: data(of: node, .needDataEvenIfRemote))
    _ = try await needed.value("the downloaded content") {
        if case .data(.loaded(let value)) = $0 { value.data == content && value.url == blobURL } else { false }
    }
    _ = try await local.value("the data locally once downloaded") {
        if case .dataIfLocal(.localData(let value)) = $0 { value.data == content } else { false }
    }
    _ = lock
}

/// The same through real sync engines: a second device of a graph gets the data's operation without
/// the blob, and needing the data downloads it.
@Test func remoteDataIsFetchedFromObjectStorage() async throws {
    let remote = InMemoryObjectStore()
    let first = try await SQLiteGraphRepository.createGraph(at: temporaryGraphDirectory("first"), options: testOptions)
    try await first.enableSync()
    let node = NID.random()
    let content = Data("synced".utf8)
    try await first.setData(content, for: node.representation)
    let firstEngine = try #require(try await SyncEngine.startIfLockAvailable(store: first, remote: remote, prefix: "test"))
    try await firstEngine.flush()

    let second = try await GraphStore.create(
        at: temporaryGraphDirectory("second"), mode: .synced, graphID: first.graphID, options: testOptions)
    let repository = await SQLiteGraphRepository(store: second)
    let local = await Recorder(repository, computeValue: data(of: node, .wantDataIfLocal))
    let secondEngine = try #require(try await SyncEngine.startIfLockAvailable(store: second, remote: remote, prefix: "test"))
    _ = try await local.value("the data remotely after downloading the operations") {
        if case .dataIfLocal(.remoteDataExists) = $0 { true } else { false }
    }

    let needed = await Recorder(repository, computeValue: data(of: node, .needDataEvenIfRemote))
    _ = try await needed.value("the content from object storage") {
        if case .data(.loaded(let value)) = $0 { value.data == content } else { false }
    }

    await secondEngine.stop()
    await firstEngine.stop()
}

/// Runs SQL on a graph's database through another connection, as another program would.
private func runSQL(_ directory: URL, _ sql: String) throws {
    var db: OpaquePointer?
    guard sqlite3_open(directory.appending(path: GraphStore.databaseFileName).path, &db) == SQLITE_OK,
          sqlite3_exec(db, sql, nil, nil, nil) == SQLITE_OK
    else {
        defer { sqlite3_close(db) }
        throw TimedOut(description: "SQL failed: \(String(cString: sqlite3_errmsg(db)))")
    }
    sqlite3_close(db)
}

/// Waits until `condition` holds, checking every 20 ms.
private func eventually(
    _ description: String, timeout: Duration = .seconds(10), _ condition: () async throws -> Bool
) async throws {
    let deadline = ContinuousClock.now + timeout
    while try await !condition() {
        guard ContinuousClock.now < deadline else { throw TimedOut(description: "timed out waiting for \(description)") }
        try await Task.sleep(for: .milliseconds(20))
    }
}

/// A stand-in engine (holding the engine lock) that serves wants for `content` until cancelled.
private func serveWants(_ store: GraphStore, _ content: Data) async throws -> Task<Void, Never> {
    let lock = try await EngineLock.tryAcquire(graph: store.directory)
    let hash = BlobHash(of: content)
    return Task {
        withExtendedLifetime(lock) {}
        while !Task.isCancelled {
            for want in (try? await store.missingWantedBlobs()) ?? [] where want.hash == hash {
                try? await store.storeDownloadedBlob(content, hash: hash)
            }
            try? await Task.sleep(for: .milliseconds(20))
        }
        withExtendedLifetime(lock) {}
    }
}

/// A synced graph with data on a node whose blob is not on this device.
private func remoteData(_ content: Data) async throws -> (SQLiteGraphRepository, NID) {
    let store = try await SQLiteGraphRepository.createGraph(at: temporaryGraphDirectory(), options: testOptions)
    try await store.enableSync()
    let node = NID.random()
    try await store.setData(content, for: node.representation)
    try FileManager.default.removeItem(at: store.blobs.url(for: BlobHash(of: content)))
    return (await SQLiteGraphRepository(store: store), node)
}

/// On a Mac the service may not be running when the data is needed: the data is unavailable (not
/// loading forever), the want stays recorded, and the data arrives once an engine runs.
@Test func dataNeededWithoutAnEngineArrivesWhenOneRuns() async throws {
    let content = Data("later".utf8)
    let (repository, node) = try await remoteData(content)
    let store = repository.store
    let needed = await Recorder(repository, computeValue: data(of: node, .needDataEvenIfRemote))
    _ = try await needed.value("unavailable without an engine") {
        if case .data(.unavailable(_, let problem)) = $0 {
            problem.description.contains("sync service isn't running (sync-engine-not-running)")
        } else { false }
    }
    #expect(try await store.blobWant(BlobHash(of: content)) != nil)
    let engine = try await serveWants(store, content)
    defer { engine.cancel() }
    _ = try await needed.value("the content") {
        if case .data(.loaded(let value)) = $0 { value.data == content } else { false }
    }
}

/// A want refused during maintenance says so, and is asked again when the maintenance ends.
@Test func dataNeededDuringMaintenanceIsAskedForAgain() async throws {
    let content = Data("after maintenance".utf8)
    let (repository, node) = try await remoteData(content)
    let store = repository.store
    let hash = BlobHash(of: content)
    try runSQL(store.directory, "UPDATE meta SET value = 'rebuilding' WHERE key = 'maintenance'")
    DarwinNotification.post()
    let needed = await Recorder(repository, computeValue: data(of: node, .needDataEvenIfRemote))
    // the want was attempted and refused
    _ = try await needed.value("the refused want") {
        if case .data(.unavailable(_, let problem)) = $0 {
            problem.description.contains("graph-in-maintenance: rebuilding")
        } else { false }
    }
    #expect(try await store.blobWant(hash) == nil)
    try runSQL(store.directory, "UPDATE meta SET value = NULL WHERE key = 'maintenance'")
    DarwinNotification.post()
    try await eventually("the want after the maintenance") { try await store.blobWant(hash) != nil }
    let engine = try await serveWants(store, content)
    defer { engine.cancel() }
    _ = try await needed.value("the content") {
        if case .data(.loaded(let value)) = $0 { value.data == content } else { false }
    }
}

/// A check of the requests that begins while a want is being refused (any graph's change
/// notification starts one) doesn't hide the refusal: it says what it read, and the refusal, which
/// comes after, stands.
@Test func aRefusedWantIsNotHiddenByACheckMeanwhile() async throws {
    let content = Data("refused meanwhile".utf8)
    let (repository, node) = try await remoteData(content)
    let store = repository.store
    try runSQL(store.directory, "UPDATE meta SET value = 'rebuilding' WHERE key = 'maintenance'")
    let (entered, enter) = AsyncStream<Void>.makeStream()
    let (released, release) = AsyncStream<Void>.makeStream()
    defer { release.finish() }
    await repository.setBeforeWant {
        enter.yield()
        for await _ in released {}
    }
    let needed = await Recorder(repository, computeValue: data(of: node, .needDataEvenIfRemote))
    for await _ in entered { break }
    // while the want is under way
    await repository.checkRequests()
    _ = try await needed.value("what the check read") {
        if case .data(.unavailable(_, let problem)) = $0 {
            problem.description.contains("(sync-engine-not-running)")
        } else { false }
    }
    release.finish()
    _ = try await needed.value("the refused want") {
        if case .data(.unavailable(_, let problem)) = $0 {
            problem.description.contains("graph-in-maintenance: rebuilding")
        } else { false }
    }
}

/// A blob file whose content doesn't match its name counts as absent: it is downloaded again.
@Test func damagedDataIsDownloadedAgain() async throws {
    let repository = try await makeRepository()
    let store = repository.store
    try await store.enableSync()
    let node = NID.random()
    let content = Data("intact".utf8)
    try await store.setData(content, for: node.representation)
    try Data("damaged".utf8).write(to: store.blobs.url(for: BlobHash(of: content)))
    let needed = await Recorder(repository, computeValue: data(of: node, .needDataEvenIfRemote))
    let engine = try await serveWants(store, content)
    defer { engine.cancel() }
    _ = try await needed.value("the intact content") {
        if case .data(.loaded(let value)) = $0 { value.data == content } else { false }
    }
}

/// Joining under the name of an existing graph fails without touching that graph's sync settings.
@Test func joiningUnderAnExistingNameKeepsItsSettings() async throws {
    let graphs = temporaryGraphDirectory("graphs")
    let defaults = try #require(UserDefaults(suiteName: "SQLiteGraphRepositoryTests-\(UUID().uuidString)"))
    let existing = AppGraphs.url(named: "mine", in: graphs)
    _ = try await SQLiteGraphRepository.createGraph(at: existing, options: testOptions)
    var original = SyncSettings()
    original.endpoint = "https://original.example"
    original.bucket = "original"
    try original.save(forGraph: existing, defaults: defaults)
    var other = original
    other.endpoint = "https://other.example"
    let credentials = InMemoryCredentialStore()
    await #expect(throws: GraphStoreError.self) {
        _ = try await AppGraphs.join(
            named: "mine", graphID: GraphID.random().hex, settings: other,
            accessKeyID: "new key", secretAccessKey: "new secret",
            in: graphs, defaults: defaults, credentials: credentials)
    }
    #expect(SyncSettings.load(forGraph: existing, defaults: defaults) == original)
    #expect(credentials.load() == nil, "credentials are saved only by a join that succeeds")
    let joined = try await AppGraphs.join(
        named: "new", graphID: GraphID.random().hex, settings: other,
        accessKeyID: "new key", secretAccessKey: "new secret",
        in: graphs, defaults: defaults, credentials: credentials)
    #expect(SyncSettings.load(forGraph: joined, defaults: defaults) == other)
    #expect(credentials.load()?.accessKeyID == "new key")
}

/// The engine recorded that a wanted blob can't be downloaded: the data is unavailable with that
/// error (not loading forever), and retrying wants it again, which clears the error.
@Test func lostDataIsUnavailableUntilRetried() async throws {
    let content = Data("lost before upload".utf8)
    let (repository, node) = try await remoteData(content)
    let store = repository.store
    let hash = BlobHash(of: content)
    let url = store.blobs.url(for: hash)
    // an engine that never downloads anything
    let lock = try #require(try await EngineLock.tryAcquire(graph: store.directory))
    let needed = await Recorder(repository, computeValue: data(of: node, .needDataEvenIfRemote))
    _ = try await needed.value("pending") {
        if case .data(.pending(url)) = $0 { true } else { false }
    }
    // the engine fails a recorded want
    try await eventually("the want") { try await store.blobWant(hash) != nil }
    let lost = "the data was lost before the device that set it uploaded it (Not found)"
    try await store.recordBlobFailure(hash, error: lost)
    _ = try await needed.value("unavailable with the engine's error") {
        if case .data(.unavailable(url, let problem)) = $0 { problem.description.contains(lost) } else { false }
    }
    await repository.retryData(of: node)
    _ = try await needed.value("pending again") {
        if case .data(.pending(url)) = $0 { true } else { false }
    }
    let want = try #require(try await store.blobWant(hash))
    #expect(want.error == nil)
    #expect(want.attempts == 0)
    withExtendedLifetime(lock) {}
}

/// A local graph whose blob file is missing can't download it: the data is unavailable.
@Test func missingDataOfALocalGraphIsUnavailable() async throws {
    let repository = try await makeRepository()
    let store = repository.store
    let node = NID.random()
    let content = Data("gone".utf8)
    try await store.setData(content, for: node.representation)
    try FileManager.default.removeItem(at: store.blobs.url(for: BlobHash(of: content)))
    let needed = await Recorder(repository, computeValue: data(of: node, .needDataEvenIfRemote))
    _ = try await needed.value("unavailable") {
        if case .data(.unavailable(_, let problem)) = $0 {
            problem.description.contains("the graph isn't synced")
                && problem.description.contains(BlobHash(of: content).hex)
        } else { false }
    }
}

/// Content read for the node's earlier data is never shown for its new data.
@Test func newDataIsNotShownWithTheOldContent() async throws {
    let store = try await SQLiteGraphRepository.createGraph(at: temporaryGraphDirectory(), options: testOptions)
    try await store.enableSync()
    let node = NID.random()
    let contentA = Data("old content".utf8)
    try await store.setData(contentA, for: node.representation)
    let repository = await SQLiteGraphRepository(store: store)
    let needed = await Recorder(repository, computeValue: data(of: node, .needDataEvenIfRemote))
    _ = try await needed.value("the old content") {
        if case .data(.loaded(let value)) = $0 { value.data == contentA } else { false }
    }
    // data from another device, whose blob isn't here
    let contentB = Data("new content from another device".utf8)
    let refB = BlobRef(hash: BlobHash(of: contentB), size: UInt64(contentB.count))
    let urlB = store.blobs.url(for: refB.hash)
    let other = try await GraphStore.open(at: store.directory, options: testOptions)
    try await other.write { tx in _ = try tx.setData(refB, for: node.representation) }
    let new = try await needed.value("the new data") { $0.neededDataURL == urlB }
    if case .data(.loaded(let value)) = new {
        Issue.record("shown with content \(String(decoding: value.data, as: UTF8.self))")
    }
}

/// A blob file whose content doesn't match its name isn't available locally.
@Test func damagedDataIsNotAvailableLocally() async throws {
    let repository = try await makeRepository()
    let store = repository.store
    let node = NID.random()
    let content = Data("intact".utf8)
    try await store.setData(content, for: node.representation)
    let url = store.blobs.url(for: BlobHash(of: content))
    try Data("damaged".utf8).write(to: url)
    let availability = await Recorder(repository, computeValue: data(of: node, .needsAvailabilityOnly))
    _ = try await availability.value("the data remotely") {
        if case .availabilityOnly(.availableRemotely(url)) = $0 { true } else { false }
    }
}

/// A local blob that can't be read (here: no permission; or an I/O error) after it was checked
/// counts as not local, like a damaged one, so data wanted only if local still completes.
@Test func unreadableLocalDataCountsAsRemote() async throws {
    let repository = try await makeRepository()
    let store = repository.store
    let node = NID.random()
    let content = Data("unreadable".utf8)
    try await store.setData(content, for: node.representation)
    let url = store.blobs.url(for: BlobHash(of: content))
    let availability = await Recorder(repository, computeValue: data(of: node, .needsAvailabilityOnly))
    _ = try await availability.value("the data locally") {
        if case .availabilityOnly(.availableLocally(url)) = $0 { true } else { false }
    }
    try FileManager.default.setAttributes([.posixPermissions: 0], ofItemAtPath: url.path)
    defer { try? FileManager.default.setAttributes([.posixPermissions: 0o644], ofItemAtPath: url.path) }
    let local = await Recorder(repository, computeValue: data(of: node, .wantDataIfLocal))
    _ = try await local.value("the data remotely") {
        if case .dataIfLocal(.remoteDataExists(url)) = $0 { true } else { false }
    }
}

/// The node screen shows the node's edges while its data is still to come.
@MainActor @Test func theNodeShowsWhileItsDataIsPending() async throws {
    let content = Data("pending".utf8)
    let (repository, node) = try await remoteData(content)
    let url = repository.store.blobs.url(for: BlobHash(of: content))
    try await repository.insertEdge(from: node, to: NID.random(), via: "child")
    // an engine that never downloads anything
    let lock = try #require(try await EngineLock.tryAcquire(graph: repository.store.directory))
    let vm = GraphRepositoryNodeVM(nid: node, graphRepository: repository)
    let subscription = Task { await vm.subscribe() }
    defer { subscription.cancel() }
    try await eventually("the node with its data pending") {
        guard case .loaded(let state) = vm.state else { return false }
        return state.links.count == 1 && state.data == .pending(url)
    }
    withExtendedLifetime(lock) {}
}

/// A deletion that the graph refuses (during maintenance) is reported.
@MainActor @Test func aRefusedDeletionIsReported() async throws {
    let repository = try await makeRepository()
    let node = try await repository.createNewNode()
    try runSQL(repository.store.directory, "UPDATE meta SET value = 'rebuilding' WHERE key = 'maintenance'")
    let vm = GraphRepositoryNodeVM(nid: node, graphRepository: repository)
    await #expect(throws: GraphStoreError.inMaintenance(.rebuilding)) {
        try await vm.forceRemove()
    }
    #expect(try await repository.store.nodeExists(node.representation))
}

/// Transitions and tags sort by code points (docs/storage-sync.md, Text is compared exactly):
/// `é` precomposed (U+00E9) after `e` with a combining accent (U+0065 U+0301), which Swift's
/// `String` `<` finds equal.
@Test func textSortsByCodePoints() {
    let precomposed = "\u{e9}"
    let combining = "e\u{301}"
    let newer = Date(timeIntervalSince1970: 2)
    let older = Date(timeIntervalSince1970: 1)
    let order = NodeSortOrder.transitionThenTimestamp(timestampOrder: .newerFirst).comparisonFunction
    #expect(order(older, newer, combining, precomposed))
    #expect(!order(newer, older, precomposed, combining))
    let sorted = [precomposed, combining].sorted(by: precedesInCodePointOrder)
    #expect(sorted.map(\.unicodeScalars.count) == [2, 1])
}

// MARK: Lists and tags

/// The sinks of the edges from `source` labelled exactly `label`.
private func sinks(of source: NID, _ label: String, _ store: GraphStore) async throws -> Set<NID> {
    Set(try await store.outgoingEdges(of: source.representation)
        .filter { EdgeLabel($0.label) == EdgeLabel(label) }
        .compactMap { NID(representation: $0.sink) })
}

/// The number of live tags (adds) of the edge.
private func liveTags(of e: GraphEdge, _ directory: URL) throws -> Int {
    var db: OpaquePointer?
    var statement: OpaquePointer?
    defer {
        sqlite3_finalize(statement)
        sqlite3_close(db)
    }
    let sql = "SELECT count(*) FROM edge WHERE s = ? AND l = ? AND o = ?"
    guard sqlite3_open(directory.appending(path: GraphStore.databaseFileName).path, &db) == SQLITE_OK,
          sqlite3_prepare_v2(db, sql, -1, &statement, nil) == SQLITE_OK
    else {
        throw TimedOut(description: "SQL failed: \(String(cString: sqlite3_errmsg(db)))")
    }
    let transient = unsafeBitCast(-1, to: sqlite3_destructor_type.self)
    for (index, text) in [e.source, e.label, e.sink].enumerated() {
        let bytes = text.utf8CString
        _ = bytes.withUnsafeBufferPointer {
            sqlite3_bind_text(statement, Int32(index + 1), $0.baseAddress, Int32($0.count - 1), transient)
        }
    }
    guard sqlite3_step(statement) == SQLITE_ROW else {
        throw TimedOut(description: "SQL failed: \(String(cString: sqlite3_errmsg(db)))")
    }
    return Int(sqlite3_column_int64(statement, 0))
}

private func inCodePointOrder(_ nids: [NID]) -> [NID] {
    nids.sorted { precedesInCodePointOrder($0.representation, $1.representation) }
}

@MainActor
private extension NodeState {
    /// The links of a list's section, or of the other links' for nil.
    func links(in list: ChildList?) -> [AnyTransitionVM] {
        switch list {
        case .favorites?: favoriteLinks ?? []
        case .worse?: worseLinks ?? []
        case nil: links
        }
    }

    func destinations(in list: ChildList?) -> Set<NID> {
        Set(links(in: list).map(\.destinationNid))
    }

    func link(to nid: NID, in list: ChildList?) -> AnyTransitionVM? {
        links(in: list).first { $0.destinationNid == nid }
    }
}

@MainActor
private func toggle(_ link: AnyTransitionVM, in list: ChildList) async throws {
    switch list {
    case .favorites: try await link.toggleFavorite()
    case .worse: try await link.toggleWorse()
    }
}

/// Putting a child in a list links it through a list node of the parent's, created with a new id when
/// there is none; taking it out removes the link and keeps the list node, which is used the next time.
@MainActor @Test(arguments: ChildList.allCases)
func aChildIsPutInAListAndTakenOut(_ list: ChildList) async throws {
    let repository = try await makeRepository()
    let store = repository.store
    let parent = try await repository.createNewNode()
    let child = try await repository.createNewNode()
    try await repository.insertEdge(from: parent, to: child, via: "child")
    let vm = GraphRepositoryNodeVM(nid: parent, graphRepository: repository)
    let subscription = Task { await vm.subscribe() }
    defer { subscription.cancel() }
    // the list node is a link of the parent's like any other
    func shows(inList: Bool) -> Bool {
        guard let state = vm.state.loaded else { return false }
        return state.destinations(in: list) == (inList ? [child] : [])
            && state.destinations(in: nil).contains(child) == !inList
    }

    try await eventually("the child among the other links") { shows(inList: false) }
    try await toggle(try #require(vm.state.loaded?.link(to: child, in: nil)), in: list)
    try await eventually("the child in the list") { shows(inList: true) }
    let listNodes = try await sinks(of: parent, list.rawValue, store)
    #expect(listNodes.count == 1)
    let listNode = try #require(listNodes.first)
    #expect(![parent, child].contains(listNode))
    #expect(try await sinks(of: listNode, "", store) == [child])

    try await toggle(try #require(vm.state.loaded?.link(to: child, in: list)), in: list)
    try await eventually("the child back among the other links") { shows(inList: false) }
    #expect(try await store.outgoingEdges(of: listNode.representation).isEmpty)
    #expect(try await sinks(of: parent, list.rawValue, store) == [listNode])

    try await toggle(try #require(vm.state.loaded?.link(to: child, in: nil)), in: list)
    try await eventually("the child in the list again") { shows(inList: true) }
    #expect(try await sinks(of: parent, list.rawValue, store) == [listNode])
    #expect(try await sinks(of: listNode, "", store) == [child])
}

/// Two devices may each create a list node of a list for the same node: the list is the union of what
/// the list nodes link to, through any label; a child taken out is unlinked from every list node, and a child
/// put in is linked from the first list node in code point order.
@MainActor @Test func aListIsTheUnionOfItsListNodes() async throws {
    let repository = try await makeRepository()
    let store = repository.store
    let parent = try await repository.createNewNode()
    let (a, b, c, d) = (NID.random(), NID.random(), NID.random(), NID.random())
    let listNodes = inCodePointOrder([NID.random(), NID.random()])
    try await store.write { tx in
        // labels that tell the links apart, so that they sort without timestamps
        for (label, child) in zip(["a", "b", "c", "d"], [a, b, c, d]) {
            try tx.insertEdge(edge(parent, label, child))
        }
        for listNode in listNodes {
            try tx.insertEdge(edge(parent, "favorites", listNode))
        }
        try tx.insertEdge(edge(listNodes[0], "", a))
        try tx.insertEdge(edge(listNodes[1], "", b))
        try tx.insertEdge(edge(listNodes[0], "", c))
        try tx.insertEdge(edge(listNodes[1], "any label", c))
    }
    let vm = GraphRepositoryNodeVM(nid: parent, graphRepository: repository)
    let subscription = Task { await vm.subscribe() }
    defer { subscription.cancel() }
    func shows(favorites: Set<NID>, others: Set<NID>) -> Bool {
        guard let state = vm.state.loaded else { return false }
        return state.destinations(in: .favorites) == favorites
            && state.destinations(in: nil) == others.union(listNodes)
    }

    try await eventually("the union of the list nodes") { shows(favorites: [a, b, c], others: [d]) }

    try await repository.set(c, of: parent, in: .favorites, included: false)
    try await eventually("the child taken out") { shows(favorites: [a, b], others: [c, d]) }
    #expect(try await sinks(of: listNodes[0], "", store) == [a])
    #expect(try await store.outgoingEdges(of: listNodes[1].representation) == [edge(listNodes[1], "", b)])

    try await repository.set(d, of: parent, in: .favorites, included: true)
    try await eventually("the child put in") { shows(favorites: [a, b, d], others: [c]) }
    #expect(try await sinks(of: listNodes[0], "", store) == [a, d])
    #expect(try await sinks(of: parent, "favorites", store) == Set(listNodes))
}

/// Putting a child in a list is an explicit add (docs/storage-sync.md, Explicit adds always add):
/// it adds the link with a fresh tag even when the child is in the list already, so that the link
/// survives a concurrent removal that did not see it. The list node's edge is left alone.
@Test func puttingAChildInAListAlwaysAdds() async throws {
    let repository = try await makeRepository()
    let store = repository.store
    let (parent, child) = (NID.random(), NID.random())
    try await repository.insertEdge(from: parent, to: child, via: "child")
    try await repository.set(child, of: parent, in: .worse, included: true)
    let listNode = try #require(try await sinks(of: parent, "worse", store).first)
    try await repository.set(child, of: parent, in: .worse, included: true)
    #expect(try liveTags(of: edge(listNode, "", child), store.directory) == 2)
    #expect(try liveTags(of: edge(parent, "worse", listNode), store.directory) == 1)
}

/// Tagging, as the CLI's `tag #todo x`: the tags node links to a new tag node (with a new id) with
/// the tag's name, and the tag node links to the node with `""`. Another node tagged so is linked
/// from the same tag node. The node screen tags the node it shows, and its links their children.
@MainActor @Test func taggingWithANewTagAndThenAnExistingOne() async throws {
    let repository = try await makeRepository()
    let store = repository.store
    let parent = try await repository.createNewNode()
    let child = try await repository.createNewNode()
    try await repository.insertEdge(from: parent, to: child, via: "child")
    let vm = GraphRepositoryNodeVM(nid: parent, graphRepository: repository)
    let subscription = Task { await vm.subscribe() }
    defer { subscription.cancel() }
    try await eventually("the child") { vm.state.loaded?.links.count == 1 }

    try await vm.addTag("todo")
    try await eventually("the node's tag") { vm.state.loaded?.tags == ["todo"] }
    let tagNodes = try await sinks(of: NID.tags, "todo", store)
    #expect(tagNodes.count == 1)
    let tagNode = try #require(tagNodes.first)
    #expect(![parent, child, NID.tags].contains(tagNode))
    #expect(try await store.outgoingEdges(of: tagNode.representation) == [edge(tagNode, "", parent)])

    let link = try #require(vm.state.loaded?.links.first)
    try await link.addTag("todo")
    #expect(try await sinks(of: NID.tags, "todo", store) == [tagNode])
    #expect(try await sinks(of: tagNode, "", store) == [parent, child])
}

/// A tag's name is normalized to NFC before it is written, and then compared exactly: a name typed
/// decomposed finds the precomposed tag, never one written decomposed. Of several tag nodes with
/// the name (created concurrently), the first in code point order is used, as the CLI's `tag`
/// takes the first match.
@Test func taggingNormalizesTheNameAndUsesTheFirstTagNode() async throws {
    let repository = try await makeRepository()
    let store = repository.store
    let decomposedTag = NID.random()
    let tagNodes = inCodePointOrder([NID.random(), NID.random()])
    try await store.write { tx in
        try tx.insertEdge(edge(NID.tags, "cafe\u{301}", decomposedTag))
        for tagNode in tagNodes {
            try tx.insertEdge(edge(NID.tags, "caf\u{e9}", tagNode))
        }
    }
    let node = NID.random()
    try await repository.addTag("cafe\u{301}", to: node)
    #expect(try await sinks(of: tagNodes[0], "", store) == [node])
    #expect(try await store.outgoingEdges(of: tagNodes[1].representation).isEmpty)
    #expect(try await store.outgoingEdges(of: decomposedTag.representation).isEmpty)

    try await repository.addTag("nai\u{308}ve", to: node)
    let labels = try await store.outgoingEdges(of: NID.tags.representation).map { EdgeLabel($0.label) }
    #expect(Set(labels) == ["cafe\u{301}", "caf\u{e9}", "na\u{ef}ve"])
    #expect(labels.count == 4)
}

/// A tag's name loses its leading and trailing white space, so that a stray space doesn't make a
/// second tag that looks the same.
@Test func taggingTrimsTheName() async throws {
    let repository = try await makeRepository()
    let node = NID.random()
    try await repository.addTag(" todo\n", to: node)
    let labels = try await repository.store.outgoingEdges(of: NID.tags.representation).map(\.label)
    #expect(labels == ["todo"])
}

/// A node's tags are told apart exactly (docs/storage-sync.md, Text is compared exactly): a tag
/// named precomposed and one named decomposed (written by another client) are two tags, on the
/// node screen and on its links, in code point order.
@MainActor @Test func canonicallyEquivalentTagsStayApart() async throws {
    let repository = try await makeRepository()
    let parent = try await repository.createNewNode()
    let child = NID.random()
    let (precomposedTag, decomposedTag) = (NID.random(), NID.random())
    try await repository.store.write { tx in
        try tx.insertEdge(edge(parent, "child", child))
        try tx.insertEdge(edge(NID.tags, "caf\u{e9}", precomposedTag))
        try tx.insertEdge(edge(NID.tags, "cafe\u{301}", decomposedTag))
        for tagNode in [precomposedTag, decomposedTag] {
            try tx.insertEdge(edge(tagNode, "", parent))
            try tx.insertEdge(edge(tagNode, "", child))
        }
    }
    let bothTags: [EdgeLabel] = ["cafe\u{301}", "caf\u{e9}"]
    let vm = GraphRepositoryNodeVM(nid: parent, graphRepository: repository)
    let subscription = Task { await vm.subscribe() }
    defer { subscription.cancel() }
    try await eventually("both tags of the node") {
        vm.state.loaded?.tags == bothTags
    }

    let link = try #require(vm.state.loaded?.links.first)
    let linkSubscription = Task { await link.subscribe() }
    defer { linkSubscription.cancel() }
    try await eventually("both tags of the link") {
        link.tags.loaded == bothTags
    }
}

// MARK: Sessions

/// An object store whose calls wait while it is closed.
private final class GatedObjectStore: ObjectStore {
    private let base = InMemoryObjectStore()
    private let state = Mutex<(closed: Bool, waiting: [CheckedContinuation<Void, Never>])>((false, []))

    /// Calls waiting for the store to open.
    var waiting: Int { state.withLock { $0.waiting.count } }

    func close() {
        state.withLock { $0.closed = true }
    }

    func open() {
        let waiting = state.withLock { state in
            state.closed = false
            defer { state.waiting = [] }
            return state.waiting
        }
        for continuation in waiting {
            continuation.resume()
        }
    }

    private func pass() async {
        await withCheckedContinuation { continuation in
            let closed = state.withLock { state in
                if state.closed {
                    state.waiting.append(continuation)
                }
                return state.closed
            }
            if !closed {
                continuation.resume()
            }
        }
    }

    func put(_ key: String, data: Data) async throws {
        await pass()
        try await base.put(key, data: data)
    }

    func get(_ key: String) async throws -> Data {
        await pass()
        return try await base.get(key)
    }

    func head(_ key: String) async throws -> ObjectInfo? {
        await pass()
        return try await base.head(key)
    }

    func delete(_ key: String) async throws {
        await pass()
        try await base.delete(key)
    }

    func list(
        prefix: String, delimiter: String?, startAfter: String?,
        continuationToken: String?, maxKeys: Int?
    ) async throws -> ListPage {
        await pass()
        return try await base.list(
            prefix: prefix, delimiter: delimiter, startAfter: startAfter,
            continuationToken: continuationToken, maxKeys: maxKeys)
    }
}

/// A session on a new synced graph whose settings name `remote`.
@MainActor
private func syncedSession(remote: any ObjectStore) async throws -> GraphSession {
    let directory = temporaryGraphDirectory()
    let store = try await SQLiteGraphRepository.createGraph(at: directory, options: testOptions)
    try await store.enableSync()
    guard let defaults = UserDefaults(suiteName: "SQLiteGraphRepositoryTests-\(UUID().uuidString)") else {
        throw TimedOut(description: "no user defaults")
    }
    var settings = SyncSettings()
    settings.endpoint = "file:///unused"
    settings.bucket = "test"
    try settings.save(forGraph: directory, defaults: defaults)
    return GraphSession(
        directory: directory,
        store: store,
        repository: await SQLiteGraphRepository(store: store),
        runsEngine: true,
        defaults: defaults,
        makeRemote: { _, _ in remote }
    )
}

/// A stop asked for while the engine is starting (new settings saved while a graph opens, say) stops
/// the engine that start starts; two starts at once start one engine.
@MainActor @Test func startsAndStopsOfTheEngineTakeTurns() async throws {
    let session = try await syncedSession(remote: InMemoryObjectStore())
    // the main actor runs these in order: the stop begins while the start is suspended
    let start = Task { await session.startEngine() }
    let stop = Task { await session.stopEngine() }
    await start.value
    await stop.value
    #expect(session.engine == nil)
    #expect(try !EngineLock.isHeld(graph: session.directory))

    let first = Task { await session.startEngine() }
    let second = Task { await session.startEngine() }
    await first.value
    await second.value
    #expect(session.engine != nil)
    #expect(session.engineProblem == nil)
    await session.stopEngine()
}

/// Background sync whose time runs out (its task is cancelled) returns at once, though the engine
/// is waiting on object storage.
@MainActor @Test func backgroundSyncReturnsWhenItsTimeRunsOut() async throws {
    let remote = GatedObjectStore()
    let session = try await syncedSession(remote: remote)
    await session.startEngine()
    let engine = try #require(session.engine)
    try await engine.flush()
    remote.close()
    try await session.store.insertEdge(edge(NID.random(), "pending", NID.random()))
    let returned = Mutex(false)
    let sync = Task { @MainActor in
        await session.syncOnce()
        returned.withLock { $0 = true }
    }
    try await eventually("the engine waiting on object storage") { remote.waiting > 0 }
    sync.cancel()
    try await eventually("background sync returning") { returned.withLock { $0 } }
    remote.open()
    await session.stopEngine()
}

/// A recovery through the iOS app (docs/storage-sync.md, Running a recovery): the engine is stopped
/// for the local step, and afterwards the session syncs under the graph's new id.
@MainActor @Test func aRecoveryThroughTheAppSyncsUnderTheNewID() async throws {
    let remote = InMemoryObjectStore()
    let session = try await syncedSession(remote: remote)
    try await session.store.addNode("a00000000000")
    await session.startEngine()
    let first = try #require(session.engine)
    let old = session.store.graphID
    let (outcome, finished) = try await session.recover(.reseed(nil)) { _ in }
    #expect(finished)
    #expect(outcome.graphID != old)
    #expect(session.store.graphID == outcome.graphID)
    let engine = try #require(session.engine)
    #expect(engine !== first)
    #expect(engine.layout == RemoteLayout(prefix: "", graph: outcome.graphID))
    let keys = await remote.keys
    #expect(keys.contains { $0.hasPrefix("\(outcome.graphID.hex)/ops/v1/") })
    await session.stopEngine()
}
