//
//  LogGraphRepository.swift
//  Nodal
//
//  Created by Devin Lehmacher on 12/23/26.
//

import Foundation
import GraphEncryption
import GraphLog
import GraphLogStore
import GraphStore

/// A ``GraphRepository`` on a SQLite graph whose labels are nodes: a `LogStore` over a directory
/// containing `graph.sqlite3` and `blobs/` (docs/storage-sync-next/local-database.md).
///
/// Every watched node is read again when the graph has changed, through this store or another program
/// (the CLI). What a node shows depends on other nodes too, those of its labels, so it isn't worth
/// finding out which nodes a change touched.
///
/// Data whose blob is in `blobs/`, intact (its content matches its name), is
/// ``FileAvailability/availableLocally(_:)``, and other data is
/// ``FileAvailability/availableRemotely(_:)``. Asking for that says that it is unavailable, since
/// nothing can download it yet.
actor LogGraphRepository: GraphRepository, NodeUpdatesSource {
    nonisolated let store: LogStore

    private var changesTask: Task<Void, Never>?

    /// Watched nodes: those with at least one live stream.
    private var watches: [NID: NodeWatch] = [:]

    init(store: LogStore) async {
        self.store = store
        // subscribed before anything is read, so that no change is missed
        let changes = await store.changes()
        changesTask = Task { [weak self] in
            for await _ in changes {
                await self?.refreshAll()
            }
        }
    }

    deinit {
        changesTask?.cancel()
    }

    // MARK: Creating and opening graphs

    /// Creates a new local graph at `directory` with the system nodes.
    static func createGraph(
        at directory: URL, options: LogStore.Options = LogStore.Options()
    ) async throws -> LogStore {
        let store = try LogStore.create(at: directory, options: options)
        try await store.ensureSystemNodes()
        return store
    }

    /// Opens a graph, and adds the system nodes that it lacks.
    static func open(
        _ directory: URL, options: LogStore.Options = LogStore.Options()
    ) async throws -> LogGraphRepository {
        let store = try LogStore(at: directory, options: options)
        do {
            try await store.ensureSystemNodes()
        } catch GraphStoreError.inMaintenance(let maintenance) {
            // it can still be read
            logWarn("not looking for missing system nodes: \(GraphStoreError.inMaintenance(maintenance))")
        }
        return await LogGraphRepository(store: store)
    }

    // MARK: GraphRepository

    func createNewNode() async throws -> NID {
        try await store.edit { try $0.createNode() }.nid
    }

    func updates<T: Sendable>(computeValue: @escaping ComputeValueClosure<T>) -> sending any AsyncSequence<T, Error> {
        DependencyTrackingUpdates<T>(source: self, computeValue: computeValue)
    }

    func deleteNode(withId id: NID) async throws {
        try await store.edit { try $0.deleteNode(id.node) }
    }

    /// The text finds or creates the label as a typed one does.
    func insertEdge(from: NID, to: NID, via transition: String) async throws {
        try await store.edit { try $0.insertEdge(from: from.node, .text(transition), to: to.node) }
    }

    func deleteEdge(from: NID, to: NID, via transition: EdgeLabel) async throws {
        // a label that is only a text means the plain labels that have it
        let identity = transition.identity ?? .plain([.known(transition.text)])
        try await store.edit { try $0.removeEdge(from: from.node, identity, to: to.node) }
    }

    func set(_ child: NID, of parent: NID, in list: ChildList, included: Bool) async throws {
        #if DEBUG
        // the app offers this only on a child's row (another device may just have removed the link,
        // which is rare enough to ignore in debug builds)
        if included {
            let isChild = try await store.view(of: parent.node).outgoing.contains { $0.node == child.node }
            assert(isChild, "\(child) is put in a list of \(parent) without being its child")
        }
        #endif
        try await store.edit {
            try $0.set(child.node, of: parent.node, inList: list.labelNode, included: included)
        }
    }

    func addTag(_ tag: String, to nid: NID) async throws {
        try await store.edit { try $0.addTag(tag, to: nid.node) }
    }

    /// Checks the blob's file again, and reads it if it is there now.
    func retryData(of nid: NID) async {
        guard let watch = watches[nid] else { return }
        watch.checked = nil
        await refresh(nid)
    }

    func keep(_ version: DataConflict.Version, in conflict: DataConflict) async throws {
        try await store.edit {
            try $0.setData(version.content, of: conflict.node.node, replacing: conflict.seen)
        }
    }

    func keepAll(in conflict: DataConflict) async throws {
        try await store.edit { try $0.split(conflict.node.node, replacing: conflict.seen) }
    }

    func data(of version: DataConflict.Version) async throws -> Data {
        switch version.content {
        case .deleted: return Data()
        case .content(_, _, let inline?): return inline
        case .content(let hash, _, nil):
            let blobs = store.blobs
            return try await Task.detached { try blobs.read(hash) }.value
        }
    }

    // MARK: NodeUpdatesSource

    func metadataUpdates(for nid: NID) async throws -> sending NodeUpdates<Node<NoAugmentation>> {
        let stream = subscribe(nid, \.metadata)
        return NodeUpdates(keepAlive: nil, values: stream)
    }

    func dataAvailabilityUpdates(for nid: NID) async throws -> sending NodeUpdates<DataAvailability> {
        let stream = subscribe(nid, \.availability)
        return NodeUpdates(keepAlive: nil, values: stream)
    }

    func dataUpdates(for nid: NID) async throws -> sending NodeUpdates<DataUpdate> {
        let stream = subscribe(nid, \.data)
        return NodeUpdates(keepAlive: nil, values: stream)
    }

    // MARK: Watching nodes

    private func subscribe<Element: Equatable & Sendable>(
        _ nid: NID, _ broadcast: KeyPath<NodeWatch, Broadcast<Element>>
    ) -> AsyncThrowingStream<Element, any Error> {
        let watch = watches[nid] ?? NodeWatch()
        watches[nid] = watch
        let (stream, continuation) = AsyncThrowingStream<Element, any Error>.makeStream()
        let id = watch[keyPath: broadcast].add(continuation)
        // also if there is a latest value: data isn't read again while nobody follows it
        Task { await refresh(nid) }
        continuation.onTermination = { [weak self] _ in
            Task { await self?.unsubscribe(nid, id) }
        }
        return stream
    }

    private func unsubscribe(_ nid: NID, _ id: UUID) {
        guard let watch = watches[nid] else { return }
        watch.remove(id)
        if watch.isUnused {
            watches[nid] = nil
        }
    }

    private func refreshAll() async {
        for nid in Array(watches.keys) {
            await refresh(nid)
        }
    }

    /// Reads a watched node again and publishes what changed.
    private func refresh(_ nid: NID) async {
        guard let watch = watches[nid] else { return }
        watch.generation += 1
        let generation = watch.generation
        // a refresh that started later may finish first; only the latest one publishes
        func isLatest() -> Bool { watches[nid] === watch && watch.generation == generation }
        do {
            let view = try await store.view(of: nid.node)
            guard isLatest() else { return }
            watch.metadata.publish(Node(view))
            if watch.availability.isEmpty && watch.data.isEmpty { return }
            let (availability, data) = try await self.data(of: nid, view, watch)
            guard isLatest() else { return }
            watch.availability.publish(availability)
            if let data, !watch.data.isEmpty { watch.data.publish(data) }
        } catch {
            logError("reading \(nid) failed: \(error)")
        }
    }

    // MARK: Data

    /// Whether the node's data is on this device, and the data itself if someone follows it. A node
    /// without data has none.
    private func data(
        of nid: NID, _ view: NodeView, _ watch: NodeWatch
    ) async throws -> (DataAvailability, DataUpdate?) {
        switch view.data {
        case .none:
            return (.noData, nil)
        case .content(let hash, _, let inline?):
            let url = try Self.file(of: inline, hash)
            return (.availableLocally(url), .content(inline, url: url))
        case .content(let hash, _, nil):
            let url = store.blobs.url(for: hash)
            if await isIntact(hash, watch) {
                if watch.data.isEmpty { return (.availableLocally(url), nil) }
                if case .content(_, url)? = watch.data.latest {
                    return (.availableLocally(url), watch.data.latest)
                }
                let blobs = store.blobs
                let content = await Task.detached { Result { try blobs.read(hash) } }.value
                switch content {
                case .success(let data): return (.availableLocally(url), .content(data, url: url))
                case .failure(let error):
                    // it changed, or can't be read, since it was checked
                    watch.checked = nil
                    return (.availableRemotely(url), .unavailable(url: url, DataProblem(describe(error))))
                }
            }
            let problem = DataProblem(
                "The data's file is missing from this device or damaged, and this version can't download it "
                    + "(\(LogStoreError.blobMissing(hash)))"
            )
            return (.availableRemotely(url), .unavailable(url: url, problem))
        case .conflict(let versions):
            let url = store.blobs.url(for: versions.compactMap(\.content.hash).min()!)
            let problem = DataProblem(
                "The data of \(nid) is in conflict between "
                    + "\(view.conflict?.contents.count ?? 0) versions (data-conflict)"
            )
            return (.availableRemotely(url), .unavailable(url: url, problem))
        }
    }

    /// Whether the blob is on this device with the content that its name says. The file is hashed once
    /// for as long as it stays the same file (``FileIdentity``), not at every refresh.
    private func isIntact(_ hash: ContentHash, _ watch: NodeWatch) async -> Bool {
        guard let file = FileIdentity(store.blobs.url(for: hash)) else { return false }
        if let checked = watch.checked, checked.hash == hash, checked.file == file {
            return checked.isIntact
        }
        let blobs = store.blobs
        // one that can't be read counts as absent, as a damaged one does
        let isIntact = await Task.detached { (try? blobs.isIntact(hash)) ?? false }.value
        watch.checked = (hash, file, isIntact)
        return isIntact
    }

    /// Small data is in the database. Its file is only for those that want one, such as "Copy data
    /// file path".
    private static func file(of data: Data, _ hash: ContentHash) throws -> URL {
        let directory = URL.cachesDirectory.appending(path: "InlineData")
        let url = directory.appending(path: hash.hex)
        if !FileManager.default.fileExists(atPath: url.path) {
            try FileManager.default.createDirectory(at: directory, withIntermediateDirectories: true)
            try data.write(to: url, options: .atomic)
        }
        return url
    }
}

/// The streams of one watched node. Only used on the repository's actor.
private final class NodeWatch {
    let metadata = Broadcast<Node<NoAugmentation>>()
    let availability = Broadcast<DataAvailability>()
    let data = Broadcast<DataUpdate>()

    /// Incremented by each refresh, so that only the latest one publishes.
    var generation = 0
    /// The last check of whether the data's blob is intact.
    var checked: (hash: ContentHash, file: FileIdentity, isIntact: Bool)?

    var isUnused: Bool { metadata.isEmpty && availability.isEmpty && data.isEmpty }

    /// Removes the stream with this id, whichever broadcast it follows.
    func remove(_ id: UUID) {
        metadata.remove(id)
        availability.remove(id)
        data.remove(id)
    }
}

private extension NID {
    var node: NodeID { NodeID(representation)! }
}

private extension NodeID {
    // both are 12 base62 characters
    var nid: NID { NID(representation: text)! }
}

private extension Date {
    init(_ time: HLC) {
        self.init(timeIntervalSince1970: TimeInterval(time.wall) / 1_000)
    }
}

private extension DataConflict {
    init(_ conflict: NodeView.Conflict) {
        self.init(
            node: conflict.node.nid,
            versions: conflict.contents.map {
                Version(content: $0.content, device: $0.device, written: Date($0.written))
            },
            seen: conflict.versions,
            canKeepAll: conflict.canSplit
        )
    }
}

private extension Node<NoAugmentation> {
    init(_ view: NodeView) {
        func transitions(_ edges: Set<NodeView.Edge>) -> [EdgeLabel: Set<NID>] {
            edges.reduce(into: [:]) { $0[EdgeLabel($1.label), default: []].insert($1.node.nid) }
        }
        self.init(
            id: view.node.nid,
            outgoing: transitions(view.outgoing),
            incoming: transitions(view.incoming),
            facts: NodeFacts(
                modified: view.times.modified.map { Date($0) },
                conflict: view.conflict.map { DataConflict($0) },
                nameConflicts: view.nameConflicts.map { DataConflict($0) },
                isReappearedStub: view.isReappearedStub
            )
        )
    }
}
