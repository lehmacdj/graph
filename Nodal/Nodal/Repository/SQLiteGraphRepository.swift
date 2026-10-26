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
/// Data availability: data whose blob is in `blobs/`, intact (its content matches its name), is
/// ``FileAvailability/availableLocally(_:)`` with the blob's file URL. Other data (only in object
/// storage, or a damaged file) is ``FileAvailability/availableRemotely(_:)`` with the URL the
/// blob's file will have once it is downloaded. Subscribing to the data of such a node (what
/// `.needDataEvenIfRemote` does) asks the sync engine for the blob; the subscription says when the
/// data can't arrive (``DataUpdate/unavailable(url:_:)``): no engine runs, the engine recorded a
/// failure, the graph isn't synced, or the want was refused.
actor SQLiteGraphRepository: GraphRepository, NodeUpdatesSource {
    nonisolated let store: GraphStore

    /// Why no engine downloads data, said when none runs.
    nonisolated let noEngineProblem: String

    private var changesTask: Task<Void, Never>?
    private var wantsTask: Task<Void, Never>?

    /// Watched nodes: those with at least one live stream.
    private var watches: [NID: NodeWatch] = [:]

    /// For tests: runs before each want is recorded, so that a test can run other work of the
    /// repository (``checkRequests()``) while a want is under way.
    private var beforeWant: (@Sendable () async -> Void)?

    func setBeforeWant(_ hook: (@Sendable () async -> Void)?) {
        beforeWant = hook
    }

    static let noSyncService = "the sync service isn't running"

    init(store: GraphStore, noEngineProblem: String = noSyncService) async {
        self.store = store
        self.noEngineProblem = noEngineProblem
        // subscribed before anything is read, so that no change is missed
        let changes = await store.changes()
        changesTask = Task { [weak self] in
            for await change in changes {
                await self?.apply(change)
            }
        }
        // The engine records a failed download, and takes or releases the engine lock, without a
        // change that `changes()` reports (no node is touched, and in this process `data_version`
        // doesn't move); every commit posts the notification.
        let notifications = DarwinNotification.observe()
        wantsTask = Task { [weak self] in
            for await _ in notifications {
                await self?.checkRequests()
            }
        }
    }

    deinit {
        changesTask?.cancel()
        wantsTask?.cancel()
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

    /// Putting a child in is an explicit add (docs/storage-sync.md, Explicit adds always add): it
    /// links the child from the parent's first list node of the list with a fresh tag, even when
    /// the link is live, creating the list node (with a new id) when the parent has none. Taking a
    /// child out removes every link to it from every list node of the list, as reading counts them
    /// all.
    func set(_ child: NID, of parent: NID, in list: ChildList, included: Bool) async throws {
        let (child, parent) = (child.representation, parent.representation)
        try await store.write { tx in
            let listNodes = try Self.sinks(of: parent, list.rawValue, tx)
            if included {
                #if DEBUG
                // the app offers this only on a child's row (another device may just have removed
                // the link, which is rare enough to ignore in debug builds)
                let isChild = try tx.outgoingEdges(of: parent).contains {
                    $0.sink.utf8.elementsEqual(child.utf8)
                }
                assert(isChild, "\(child) is put in a list of \(parent) without being its child")
                #endif
                let listNode = try listNodes.first ?? Self.createNode(parent, list.rawValue, tx)
                try tx.insertEdge(GraphEdge(source: listNode, label: "", sink: child))
            } else {
                for listNode in listNodes {
                    for edge in try tx.outgoingEdges(of: listNode)
                    where edge.sink.utf8.elementsEqual(child.utf8) {
                        try tx.removeEdge(edge)
                    }
                }
            }
        }
    }

    /// As the CLI's `tag #tag node`: links the node with `""` from the first tag node with the tag's
    /// name, creating the tag node (with a new id) when there is none. The link is an explicit add,
    /// as in ``set(_:of:in:included:)``.
    func addTag(_ tag: String, to nid: NID) async throws {
        let tag = tag.trimmingCharacters(in: .whitespacesAndNewlines).precomposedStringWithCanonicalMapping
        let nid = nid.representation
        let tags = NID.tags.representation
        try await store.write { tx in
            let tagNode = try Self.sinks(of: tags, tag, tx).first ?? Self.createNode(tags, tag, tx)
            try tx.insertEdge(GraphEdge(source: tagNode, label: "", sink: nid))
        }
    }

    /// The sinks of the edges from `source` labelled exactly `label`, in code point order.
    private static func sinks(
        of source: String,
        _ label: String,
        _ tx: WriteTransaction
    ) throws -> [String] {
        try tx.outgoingEdges(of: source)
            .filter { EdgeLabel($0.label) == EdgeLabel(label) }
            .map(\.sink)
            .sorted(by: precedesInCodePointOrder)
    }

    /// Creates a node with a new id that `source` links to with `label`.
    private static func createNode(
        _ source: String,
        _ label: String,
        _ tx: WriteTransaction
    ) throws -> String {
        let node = try tx.createNode()
        // the node is new, so this adds whether or not it is explicit
        try tx.insertEdge(GraphEdge(source: source, label: label, sink: node))
        return node
    }

    /// Wants the data again (which clears an error the engine recorded) and reads it again.
    func retryData(of nid: NID) async {
        guard let watch = watches[nid] else { return }
        watch.requested = nil
        watch.checked = nil
        await refresh(nid)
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
        if broadcast != \NodeWatch.metadata, let state = watch.state, state.data != nil, state.isLocal == nil {
            // read before anyone followed the data, so its blob wasn't checked
            Task { await refresh(nid) }
        }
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
            state = try await readState(of: nid, watch: watch)
        } catch {
            logError("reading \(nid) failed: \(error)")
            return
        }
        // a refresh that started later may have finished first; keep only the latest
        guard watches[nid] === watch, watch.generation == generation else { return }
        watch.state = state
        watch.metadata.publish(state.node)
        if let availability = state.availability(in: store.blobs) {
            watch.availability.publish(availability)
        }
        updateData(of: nid, watch: watch, state: state)
    }

    private func readState(of nid: NID, watch: NodeWatch) async throws -> StoredNodeState {
        guard let record = try await store.node(nid.representation) else {
            // a node that doesn't exist (yet, or any more) has no edges and no data
            return StoredNodeState(node: Node(id: nid, outgoing: [:], incoming: [:]), data: nil, isLocal: nil)
        }
        var isLocal: Bool?
        // checking means hashing the blob: only for nodes whose data someone follows
        if let data = record.data, !watch.availability.isEmpty || !watch.data.isEmpty {
            isLocal = await isIntact(data.hash, watch: watch)
        }
        return StoredNodeState(
            node: Node(
                id: nid,
                outgoing: Self.transitions(record.outgoing, endpoint: \.sink),
                incoming: Self.transitions(record.incoming, endpoint: \.source)
            ),
            data: record.data,
            isLocal: isLocal
        )
    }

    /// Whether the blob is downloaded with the content its name says. The file is hashed once for
    /// as long as it stays the same file (``FileIdentity``), not at every refresh.
    private func isIntact(_ hash: BlobHash, watch: NodeWatch) async -> Bool {
        guard let file = FileIdentity(store.blobs.url(for: hash)) else { return false }
        if let checked = watch.checked, checked.hash == hash, checked.file == file {
            return checked.intact
        }
        let blobs = store.blobs
        let intact = await Task.detached { blobs.isIntact(hash) }.value
        watch.checked = (hash, file, intact)
        return intact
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
    /// the sync engine for it otherwise (a damaged file counts as absent: the engine downloads it
    /// again and replaces the file).
    ///
    /// Asking is wanting the blob; the engine then downloads it (when it runs: on a Mac, when
    /// `graph-syncd` starts) and the commit that stores it refreshes the node. A want that could not be
    /// recorded (for example during maintenance) is asked again at the node's next refresh, which the
    /// commit that ends the maintenance brings. A download that fails is the engine's to retry, or
    /// the user's (``retryData(of:)``).
    private func updateData(of nid: NID, watch: NodeWatch, state: StoredNodeState) {
        guard !watch.data.isEmpty else { return }
        guard let blob = state.data else {
            watch.requested = nil
            return
        }
        switch state.isLocal {
        case true?:
            watch.requested = nil
            read(blob.hash, for: nid, watch: watch)
        case false?:
            request(blob.hash, for: nid, watch: watch)
        case nil:
            // not checked yet: the refresh that checks it follows
            break
        }
    }

    /// Reads a local blob for a watched node's data subscribers.
    private func read(_ hash: BlobHash, for nid: NID, watch: NodeWatch) {
        let url = store.blobs.url(for: hash)
        if case .content(_, url)? = watch.data.latest { return }
        guard watch.reading != hash else { return }
        watch.reading = hash
        let blobs = store.blobs
        Task {
            let result = await Task.detached { Result { () throws(GraphStoreError) in try blobs.read(hash, verify: true) } }.value
            guard watches[nid] === watch, watch.reading == hash else { return }
            watch.reading = nil
            switch result {
            case .success(let data):
                watch.data.publish(.content(data, url: url))
            case .failure(let error):
                // The file changed, or can't be read (no permission, an I/O error), since it was
                // checked: check it again. A file that can't be read counts as absent, as a damaged
                // one does (the engine replaces it), so data wanted only if local isn't left waiting.
                logWarn("reading the data of \(nid) failed (\(error)); checking it again")
                watch.checked = nil
                await refresh(nid)
            }
        }
    }

    /// Wants the blob for a watched node, once per watch unless the want could not be recorded,
    /// and publishes where getting it stands.
    private func request(_ hash: BlobHash, for nid: NID, watch: NodeWatch) {
        guard watch.requested != hash else { return }
        watch.requested = hash
        watch.requestGeneration += 1
        let generation = watch.requestGeneration
        Task {
            let (update, wanted) = await requestState(hash, want: true)
            guard watches[nid] === watch, watch.requested == hash else { return }
            if !wanted {
                // Asked again at the next refresh. A check that began meanwhile didn't know that
                // the want was refused (it would say the data is on its way, or that no engine
                // runs): it doesn't publish, and the refusal stands until then.
                watch.requested = nil
                watch.requestGeneration += 1
            } else if watch.requestGeneration != generation {
                // a check that began later read a later state
                return
            }
            if case .unavailable(_, let problem) = update {
                logWarn("the data of \(nid) is unavailable: \(problem)")
            }
            watch.data.publish(update)
        }
    }

    /// After a commit by anyone (the notification): publishes again where each outstanding request
    /// stands, which catches a failure the engine recorded and an engine starting or stopping. It
    /// runs at every notification (of any graph), so it reads nothing unless a request is
    /// outstanding, and tests the engine lock once for all of them.
    func checkRequests() async {
        let outstanding = watches.filter { _, watch in
            guard let hash = watch.requested else { return false }
            return !watch.data.isEmpty && watch.state?.data?.hash == hash
        }
        guard !outstanding.isEmpty else { return }
        let engineRunning = Result { () throws(GraphStoreError) in
            try EngineLock.isHeld(graph: store.directory)
        }
        for (nid, watch) in outstanding {
            guard let hash = watch.requested else { continue }
            // checks overlap (each notification starts one): only the latest begun publishes
            watch.requestGeneration += 1
            let generation = watch.requestGeneration
            let (update, _) = await requestState(hash, want: false, engineRunning: engineRunning)
            guard watches[nid] === watch, watch.requested == hash,
                  watch.requestGeneration == generation
            else { continue }
            watch.data.publish(update)
        }
    }

    /// Wants the blob when `want`, and says where getting it stands; `wanted` is false when the
    /// want could not be recorded. `engineRunning` is the outcome of testing the engine lock, if
    /// the caller tested it already.
    private func requestState(
        _ hash: BlobHash,
        want: Bool,
        engineRunning: Result<Bool, GraphStoreError>? = nil
    ) async -> (update: DataUpdate, wanted: Bool) {
        let url = store.blobs.url(for: hash)
        do {
            guard try await store.mode() == .synced else {
                return (.unavailable(url: url, DataProblem(
                    "The data's file is missing from this device, and the graph isn't synced, so it "
                        + "can't be downloaded (\(GraphStoreError.blobNotFound(hash)))"
                )), true)
            }
            if want {
                await beforeWant?()
                try await store.want(hash)
            }
        } catch {
            return (.unavailable(url: url, DataProblem("Can't ask for the data: \(describe(error))")), false)
        }
        do {
            if let error = try await store.blobWant(hash)?.error {
                return (.unavailable(url: url, DataProblem(
                    GraphStoreError.blobFetchFailed(hash, reason: error).description
                )), true)
            }
            let running = try engineRunning?.get() ?? EngineLock.isHeld(graph: store.directory)
            guard running else {
                return (.unavailable(url: url, DataProblem(
                    "Can't download the data: \(noEngineProblem) (sync-engine-not-running)"
                )), true)
            }
            return (.pending(url: url), true)
        } catch {
            return (.unavailable(url: url, DataProblem("Can't check on the data: \(describe(error))")), true)
        }
    }
}

/// Identifies a file's content as of a check: a replaced file (a download renames a new file into
/// place) or a file changed in place has another identity.
private struct FileIdentity: Equatable {
    let inode: UInt64
    let size: Int64
    let modified: timespec

    init?(_ url: URL) {
        var info = stat()
        guard stat(url.path, &info) == 0 else { return nil }
        inode = UInt64(info.st_ino)
        size = Int64(info.st_size)
        modified = info.st_mtimespec
    }

    static func == (lhs: FileIdentity, rhs: FileIdentity) -> Bool {
        lhs.inode == rhs.inode && lhs.size == rhs.size
            && lhs.modified.tv_sec == rhs.modified.tv_sec && lhs.modified.tv_nsec == rhs.modified.tv_nsec
    }
}

/// What a watched node looked like when it was last read.
private struct StoredNodeState {
    let node: Node<NoAugmentation>
    let data: BlobRef?
    /// Whether the data's blob is downloaded and intact; nil if that wasn't checked, because no one
    /// followed the node's data availability or data when it was read.
    let isLocal: Bool?

    /// nil if not known.
    func availability(in blobs: BlobStore) -> DataAvailability? {
        guard let data else { return .noData }
        guard let isLocal else { return nil }
        let url = blobs.url(for: data.hash)
        return isLocal ? .availableLocally(url) : .availableRemotely(url)
    }
}

/// The streams of one watched node. Only used on the repository's actor.
private final class NodeWatch {
    let metadata = Broadcast<Node<NoAugmentation>>()
    let availability = Broadcast<DataAvailability>()
    let data = Broadcast<DataUpdate>()

    var state: StoredNodeState?

    /// Incremented by each refresh, so that only the latest one publishes.
    var generation = 0

    /// The blob being read for the data subscribers.
    var reading: BlobHash?
    /// The blob asked for, for the data subscribers.
    var requested: BlobHash?
    /// Incremented by each request and check, so that only the latest one's outcome is published.
    var requestGeneration = 0
    /// The last check of whether the data's blob is intact.
    var checked: (hash: BlobHash, file: FileIdentity, intact: Bool)?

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
