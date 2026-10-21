//
//  SQLiteGraphRepository.swift
//  Nodal
//
//  Created by Devin Lehmacher on 10/21/26.
//

import Foundation
import GraphStore

/// A ``GraphRepository`` on a SQLite graph (docs/storage-sync.md): a `GraphStore` over a directory
/// containing `graph.sqlite3` and `blobs/`.
///
/// Every watched node is reread when `GraphStore.changes()` reports a commit that touched it (in
/// this process, including the embedded sync engine's) or a commit by another process (the CLI,
/// `graph-syncd`), so nothing polls.
///
/// Data availability: data whose blob is in `blobs/` is ``FileAvailability/availableLocally(_:)``
/// with the blob's file URL. Data that is only in object storage is
/// ``FileAvailability/availableRemotely(_:)`` with the URL the blob's file will have once it is
/// downloaded (the same file URL, which doesn't exist yet). Subscribing to the data of such a node
/// (what `.needDataEvenIfRemote` does) asks the sync engine for the blob.
actor SQLiteGraphRepository: GraphRepository, NodeUpdatesSource {
    nonisolated let store: GraphStore

    private var changesTask: Task<Void, Never>?

    /// Watched nodes: those with at least one live stream.
    private var watches: [NID: NodeWatch] = [:]

    init(store: GraphStore) async {
        self.store = store
        // subscribed before anything is read, so that no change is missed
        let changes = await store.changes()
        changesTask = Task { [weak self] in
            for await change in changes {
                await self?.apply(change)
            }
        }
    }

    deinit {
        changesTask?.cancel()
    }

    // MARK: Creating graphs

    /// The edges that the CLI creates between the system nodes of every graph
    /// (`Graph.SystemNodes.Init.systemEdges`).
    static let systemEdges: [GraphEdge] = [
        ("0daCJjMrQel8", "origin", "000000000000"),
        ("0daCJjMrQel8", "tags", "pbYxBO6fzBQV"),
        ("0daCJjMrQel8", "import-dates", "S00KkOYoVpFu"),
        ("0daCJjMrQel8", "file-hashes", "AhQufiPzgyRf"),
        ("0daCJjMrQel8", "import-urls", "a0fVkm0kR7KE"),
        ("0daCJjMrQel8", "historical-special-nodes", "3JJvxFUHGAA1"),
        ("3JJvxFUHGAA1", "sequence-ids", "VEfLhuTgZ88Z"),
        ("0daCJjMrQel8", "mime-types", "927u9Xyky2pC"),
        ("0daCJjMrQel8", "file-extensions", "zsBuPkn5mh8F"),
    ].map { GraphEdge(source: $0.0, label: $0.1, sink: $0.2) }

    /// Creates a new local graph at `directory` with the system nodes, in one transaction. The system
    /// edges are only made sure of (docs/storage-sync.md, Merge semantics); the user's edges always add.
    static func createGraph(
        at directory: URL,
        options: GraphStore.Options = GraphStore.Options()
    ) async throws -> GraphStore {
        let store = try await GraphStore.create(at: directory, options: options)
        try await store.write { tx in
            for edge in systemEdges {
                try tx.ensureEdge(edge)
            }
        }
        return store
    }

    // MARK: GraphRepository

    struct InvalidNodeID: Error, CustomStringConvertible {
        let text: String
        var description: String { "the store returned \(text), which is not a NID" }
    }

    func createNewNode() async throws -> NID {
        let text = try await store.createNode()
        guard let nid = NID(representation: text) else { throw InvalidNodeID(text: text) }
        return nid
    }

    func updates<T: Sendable>(computeValue: @escaping ComputeValueClosure<T>) -> sending any AsyncSequence<T, Error> {
        DependencyTrackingUpdates<T>(source: self, computeValue: computeValue)
    }

    func deleteNode(withId id: NID) async throws {
        try await store.deleteNode(id.representation)
    }

    func insertEdge(from: NID, to: NID, via transition: String) async throws {
        try await store.insertEdge(GraphEdge(source: from.representation, label: transition, sink: to.representation))
    }

    func deleteEdge(from: NID, to: NID, via transition: String) async throws {
        try await store.removeEdge(GraphEdge(source: from.representation, label: transition, sink: to.representation))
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

    func dataUpdates(for nid: NID) async throws -> sending NodeUpdates<Data> {
        let stream = subscribe(nid, \.data)
        if let watch = watches[nid], let state = watch.state {
            // the watch may have been read before anyone needed its data
            updateData(of: nid, watch: watch, state: state)
        }
        return NodeUpdates(keepAlive: nil, values: stream)
    }

    // MARK: Watching nodes

    private func subscribe<Element: Equatable & Sendable>(
        _ nid: NID,
        _ broadcast: KeyPath<NodeWatch, Broadcast<Element>>
    ) -> AsyncThrowingStream<Element, any Error> {
        let watch: NodeWatch
        if let existing = watches[nid] {
            watch = existing
        } else {
            watch = NodeWatch()
            watches[nid] = watch
            Task { await refresh(nid) }
        }
        let (stream, continuation) = AsyncThrowingStream<Element, any Error>.makeStream()
        let id = watch[keyPath: broadcast].add(continuation)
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

    private func apply(_ change: GraphChange) {
        switch change {
        case .nodes(let touched):
            for text in touched {
                if let nid = NID(representation: text), watches[nid] != nil {
                    Task { await refresh(nid) }
                }
            }
        case .external:
            for nid in watches.keys {
                Task { await refresh(nid) }
            }
        }
    }

    /// Rereads a watched node and publishes what changed.
    private func refresh(_ nid: NID) async {
        guard let watch = watches[nid] else { return }
        watch.generation += 1
        let generation = watch.generation
        let state: StoredNodeState
        do {
            state = try await readState(of: nid)
        } catch {
            logError("reading \(nid) failed: \(error)")
            return
        }
        // a refresh that started later may have finished first; keep only the latest
        guard watches[nid] === watch, watch.generation == generation else { return }
        watch.state = state
        watch.metadata.publish(state.node)
        watch.availability.publish(state.availability(in: store.blobs))
        updateData(of: nid, watch: watch, state: state)
    }

    private func readState(of nid: NID) async throws -> StoredNodeState {
        guard let record = try await store.node(nid.representation) else {
            // a node that doesn't exist (yet, or any more) has no edges and no data
            return StoredNodeState(node: Node(id: nid, outgoing: [:], incoming: [:]), data: nil, isLocal: false)
        }
        return StoredNodeState(
            node: Node(
                id: nid,
                outgoing: Self.transitions(record.outgoing, endpoint: \.sink),
                incoming: Self.transitions(record.incoming, endpoint: \.source)
            ),
            data: record.data,
            isLocal: record.data.map { store.blobs.contains($0.hash) } ?? false
        )
    }

    /// The edges by label, labels compared exactly (see ``EdgeLabel``).
    private static func transitions(
        _ edges: Set<GraphEdge>,
        endpoint: KeyPath<GraphEdge, String>
    ) -> [EdgeLabel: Set<NID>] {
        var result = [EdgeLabel: Set<NID>]()
        for edge in edges {
            guard let nid = NID(representation: edge[keyPath: endpoint]) else {
                logWarn("skipping edge with an invalid NID: \(edge)")
                continue
            }
            result[EdgeLabel(edge.label), default: []].insert(nid)
        }
        return result
    }

    /// Publishes the node's data to its data subscribers: reads the blob when it is local, and asks
    /// the sync engine for it when it is only remote, or when the local file's content doesn't match its
    /// name (which counts as absent: the engine downloads it again and replaces the file).
    ///
    /// Asking is wanting the blob; the engine then downloads it (when it runs: on a Mac, when
    /// `graph-syncd` starts) and the commit that stores it refreshes the node. A want that could not be
    /// recorded (for example during maintenance) is asked again at the node's next refresh, which the
    /// commit that ends the maintenance brings. A download that fails is the engine's to retry.
    private func updateData(of nid: NID, watch: NodeWatch, state: StoredNodeState) {
        guard !watch.data.isEmpty, let blob = state.data else { return }
        let url = store.blobs.url(for: blob.hash)
        let damaged = state.isLocal && watch.damaged.map {
            $0.hash == blob.hash && $0.file == Self.fileIdentity(url)
        } == true
        if state.isLocal && !damaged {
            guard watch.publishedDataHash != blob.hash, watch.reading != blob.hash else { return }
            watch.reading = blob.hash
            let blobs = store.blobs
            Task {
                let result = await Task.detached { Result { try blobs.read(blob.hash, verify: true) } }.value
                guard watches[nid] === watch, watch.reading == blob.hash else { return }
                watch.reading = nil
                switch result {
                case .success(let data):
                    watch.damaged = nil
                    watch.publishedDataHash = blob.hash
                    watch.data.publish(data)
                case .failure(GraphStoreError.blobHashMismatch):
                    logWarn("the data of \(nid) doesn't match its hash; downloading it again")
                    watch.damaged = (blob.hash, Self.fileIdentity(url))
                    request(blob.hash, for: nid, watch: watch)
                case .failure(let error):
                    logError("reading the data of \(nid) failed: \(error)")
                }
            }
        } else {
            request(blob.hash, for: nid, watch: watch)
        }
    }

    /// Wants the blob for a watched node, once per watch unless the want could not be recorded.
    private func request(_ hash: BlobHash, for nid: NID, watch: NodeWatch) {
        guard watch.requested != hash else { return }
        watch.requested = hash
        Task { [store] in
            do {
                try await store.want(hash)
                if try !EngineLock.isHeld(graph: store.directory) {
                    logWarn("the data of \(nid) arrives once the sync service runs")
                }
            } catch {
                logError("can't ask for the data of \(nid): \(error)")
                if watches[nid] === watch, watch.requested == hash {
                    watch.requested = nil
                }
            }
        }
    }

    /// Identifies a file (its inode), so that a replaced file is read again.
    private static func fileIdentity(_ url: URL) -> UInt64? {
        var info = stat()
        guard stat(url.path, &info) == 0 else { return nil }
        return UInt64(info.st_ino)
    }
}

/// What a watched node looked like when it was last read.
private struct StoredNodeState {
    let node: Node<NoAugmentation>
    let data: BlobRef?
    /// Whether the data's blob is downloaded.
    let isLocal: Bool

    func availability(in blobs: BlobStore) -> DataAvailability {
        guard let data else { return .noData }
        let url = blobs.url(for: data.hash)
        return isLocal ? .availableLocally(url) : .availableRemotely(url)
    }
}

/// The streams of one watched node. Only used on the repository's actor.
private final class NodeWatch {
    let metadata = Broadcast<Node<NoAugmentation>>()
    let availability = Broadcast<DataAvailability>()
    let data = Broadcast<Data>()

    var state: StoredNodeState?

    /// Incremented by each refresh, so that only the latest one publishes.
    var generation = 0

    /// The blob whose content was last published to the data subscribers.
    var publishedDataHash: BlobHash?
    /// The blob being read for the data subscribers.
    var reading: BlobHash?
    /// The blob asked for, for the data subscribers.
    var requested: BlobHash?
    /// A local blob file found not to match its name, until it is replaced.
    var damaged: (hash: BlobHash, file: UInt64?)?

    var isUnused: Bool { metadata.isEmpty && availability.isEmpty && data.isEmpty }

    /// Removes the stream with this id, whichever broadcast it follows.
    func remove(_ id: UUID) {
        metadata.remove(id)
        availability.remove(id)
        data.remove(id)
    }
}

/// A value and the streams that follow it: a new stream gets the latest value first.
private final class Broadcast<Element: Equatable & Sendable> {
    private var continuations = [UUID: AsyncThrowingStream<Element, any Error>.Continuation]()
    private(set) var latest: Element?

    var isEmpty: Bool { continuations.isEmpty }

    func add(_ continuation: AsyncThrowingStream<Element, any Error>.Continuation) -> UUID {
        let id = UUID()
        continuations[id] = continuation
        if let latest {
            continuation.yield(latest)
        }
        return id
    }

    func remove(_ id: UUID) {
        continuations[id] = nil
    }

    func publish(_ value: Element) {
        guard value != latest else { return }
        latest = value
        for continuation in continuations.values {
            continuation.yield(value)
        }
    }
}
