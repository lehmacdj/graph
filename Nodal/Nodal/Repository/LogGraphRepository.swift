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
import GraphSync
import SyncService

/// A ``GraphRepository`` on a SQLite graph: a `LogStore` over a directory
/// containing `graph.sqlite3` and `blobs/` (docs/storage-sync/local-database.md).
///
/// Every watched node is read again when the graph has changed, through this store or another program
/// (the CLI). What a node shows depends on other nodes too, those of its labels, so it isn't worth
/// finding out which nodes a change touched.
///
/// Data whose blob is in `blobs/`, intact (its content matches its name), is
/// ``FileAvailability/availableLocally(_:)``, and other data is
/// ``FileAvailability/availableRemotely(_:)``. Asking for that has the sync engine download it
/// (``DataDownloads``).
actor LogGraphRepository: GraphRepository, NodeUpdatesSource {
    nonisolated let store: LogStore
    private let downloads: DataDownloads
    /// The most that opening a node downloads by itself, in bytes
    /// (docs/storage-sync/imports-types-and-migration.md, Reading types).
    private let automaticDownloadLimit: UInt64

    private var changesTask: Task<Void, Never>?

    /// Watched nodes: those with at least one live stream.
    private var watches: [NID: NodeWatch] = [:]

    /// How often a node was read with all of its edges, for the tests.
    private(set) var readings = 0

    /// For the tests.
    func followsEdges(of nid: NID) -> Bool { watches[nid].map { !$0.metadata.isEmpty } ?? false }

    /// The files of label texts that this repository has asked for.
    private var askedTexts: Set<ContentHash> = []

    init(
        store: LogStore, configuration: ConfigurationFile = .app,
        automaticDownloadLimit: UInt64 = LogStore.largestUnaskedFile
    ) async {
        self.store = store
        self.automaticDownloadLimit = automaticDownloadLimit
        downloads = DataDownloads(store: store, configuration: configuration)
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
        at directory: URL, options: LogStore.Options
    ) async throws -> LogStore {
        let store = try LogStore.create(at: directory, options: options)
        try await store.ensureSystemNodes()
        return store
    }

    /// Opens a graph, and adds the system nodes that it lacks.
    static func open(
        _ directory: URL, options: LogStore.Options
    ) async throws -> LogGraphRepository {
        try await open(try LogStore(at: directory, options: options))
    }

    static func open(_ store: LogStore) async throws -> LogGraphRepository {
        do {
            try await store.ensureSystemNodes()
        } catch GraphStoreError.inMaintenance(let maintenance) {
            // it can still be read
            logWarn("not looking for missing system nodes: \(GraphStoreError.inMaintenance(maintenance))")
        }
        // The removal can have begun after the store was opened. Then not even reading is allowed.
        if try await store.maintenance() == .removing { throw GraphStoreError.inMaintenance(.removing) }
        return await LogGraphRepository(store: store)
    }

    // MARK: GraphRepository

    func updates<T: Sendable>(computeValue: @escaping ComputeValueClosure<T>) -> sending any AsyncSequence<T, Error> {
        DependencyTrackingUpdates<T>(source: self, computeValue: computeValue)
    }

    func linkedNodeUpdates(for nid: NID) -> sending any AsyncSequence<LinkedNode, Error> {
        subscribe(nid, \.linked)
    }

    func dataUpdates(for nid: NID, _ need: DataNeed) -> sending any AsyncSequence<UntypedDataValue, Error> {
        DependencyTrackingUpdates(source: NodesWithoutEdges(repository: self)) {
            try $0.fetch(nid: nid, untypedDataNeed: need).data
        }
    }

    func deleteNode(withId id: NID) async throws {
        try await store.edit { try $0.deleteNode(id.node) }
    }

    func edgesDeleted(with nid: NID) async throws -> DeletedEdges {
        try await store.edgesDeleted(with: nid.node)
    }

    nonisolated var isEditable: Bool { true }

    func deleteEdge(from: NID, to: NID, via transition: EdgeLabel, evenIfLost: Bool) async throws {
        try await store.edit {
            try $0.removeLink(
                from: from.node, transition.identityOrPlain, to: to.node, evenIfLost: evenIfLost)
        }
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

    func removeTag(_ tag: EdgeLabel, from nid: NID, evenIfLost: Bool) async throws {
        try await store.edit {
            try $0.removeTag(tag.identityOrPlain, from: nid.node, evenIfLost: evenIfLost)
        }
    }

    /// Checks the blob's file again, and reads it if it is there now, or asks for it again, however
    /// large it is. Asking is what the database keeps, so it is done here and not by the download, which
    /// ends when the user leaves the node.
    func retryData(of nid: NID, at url: URL) async {
        do {
            // other data that came meanwhile isn't what the user has asked for
            if case .content(let hash, _, nil) = try await store.data(of: nid.node),
               store.blobs.url(for: hash) == url, await !isIntact(hash) {
                try await store.want(hash)
            }
        } catch LogStoreError.blobMissing {
            // only this device has the graph, as the refresh finds out too
        } catch {
            logError("asking for the data of \(nid) failed: \(error)")
            watches[nid]?.data.publish(.unavailable(url: url, problem(error)))
            return
        }
        guard let watch = watches[nid] else { return }
        watch.checked = nil
        watch.download = nil
        await refresh(nid)
    }

    /// A copy, made now: a program that saved over the graph's own file would destroy the data.
    func dataFile(of nid: NID) async throws -> URL {
        let directory = FileManager.default.temporaryDirectory
            .appending(path: "Copied data").appending(path: UUID().uuidString)
        do {
            guard let copy = try await store.copyData(of: nid.node, to: directory) else {
                throw DataProblem("This node has no data, or its data is in conflict (no-data)")
            }
            return copy
        } catch LogStoreError.blobMissing(let hash) {
            throw DataProblem(
                "The data isn't on this device yet, or its file is damaged. Open the node to download it "
                    + "(\(LogStoreError.blobMissing(hash)))")
        } catch let error as LogStoreError {
            throw problem(error)
        }
    }

    /// GraphKit's errors name commands of `ge`.
    private func problem(_ error: any Error) -> DataProblem {
        DataProblem(SyncAdvice.app.adapted(describe(error), of: store.directory))
    }

    func dataDescription(of nid: NID) async throws -> DataDescription? {
        guard case .content(_, let size, _) = try await store.data(of: nid.node) else { return nil }
        return DataDescription(type: try await store.types(of: [nid.node])[nid.node]?.first, size: size)
    }

    func keep(_ version: DataConflict.Version, in conflict: DataConflict) async throws {
        try await store.edit {
            try $0.setData(version.content, of: conflict.node.node, replacing: conflict.seen)
        }
    }

    func keepAll(in conflict: DataConflict) async throws {
        try await store.edit { try $0.split(conflict.node.node, replacing: conflict.seen) }
    }

    func dataUpdates(
        of version: DataConflict.Version, downloading: Bool
    ) async -> AsyncStream<Loading<LocalData>> {
        AsyncStream { continuation in
            let task = Task {
                await followData(of: version, downloading: downloading) { continuation.yield($0) }
                continuation.finish()
            }
            continuation.onTermination = { _ in task.cancel() }
        }
    }

    private func followData(
        of version: DataConflict.Version, downloading: Bool, _ tell: (Loading<LocalData>) -> Void
    ) async {
        guard case .content(let hash, _, let inline) = version.content else { return tell(.loaded(LocalData(Data()))) }
        if let inline {
            do {
                return tell(.loaded(LocalData(try hash.checked(inline))))
            } catch {
                return tell(.failed(problem(error)))
            }
        }
        if await !isIntact(hash) {
            if !downloading { return tell(.idle) }
            download: for await state in downloads.follow(hash) {
                switch state {
                case .coming: tell(.loading)
                case .failed(let problem): tell(.failed(problem))
                case .arrived: break download
                }
            }
            if Task.isCancelled { return }
        }
        do {
            tell(.loaded(try LocalData(file: store.blobs.url(for: hash))))
        } catch {
            tell(.failed(problem(error)))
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
        let isFirst = watch[keyPath: broadcast].isEmpty
        let (stream, continuation) = AsyncThrowingStream<Element, any Error>.makeStream()
        let id = watch[keyPath: broadcast].add(continuation)
        // others who follow the metadata have it as of the last change that was announced, which is all
        // that a watcher gets later too
        if isFirst || watch.hasFailed || broadcast != \.metadata {
            watch.hasFailed = false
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
        if watch.data.isEmpty { watch.download = nil }
        if watch.isUnused {
            watches[nid] = nil
        }
    }

    private func refreshAll() async {
        for nid in Array(watches.keys) {
            await refresh(nid)
        }
    }

    /// Reads what is followed of a node again and publishes what changed. Its edges can be a hundred
    /// thousand, so they are read only for whoever follows them.
    private func refresh(_ nid: NID) async {
        guard let watch = watches[nid] else { return }
        watch.generation += 1
        let generation = watch.generation
        // a refresh that started later may finish first; only the latest one publishes
        func isLatest() -> Bool { watches[nid] === watch && watch.generation == generation }
        do {
            var current: NodeData?
            if !watch.metadata.isEmpty {
                readings += 1
                let view = try await store.view(of: nid.node)
                guard isLatest() else { return }
                watch.metadata.publish(Node(view))
                askForTexts(of: [view.outgoing, view.incoming].joined().map(\.label))
                current = view.data
            }
            if !watch.linked.isEmpty {
                let summary = try await store.summary(of: nid.node)
                guard isLatest() else { return }
                watch.linked.publish(LinkedNode(summary))
                askForTexts(of: summary.tags)
            }
            if watch.availability.isEmpty && watch.data.isEmpty { return }
            if current == nil { current = try await store.data(of: nid.node) }
            guard isLatest(), let current else { return }
            let (availability, data) = await self.data(of: nid, current, watch)
            guard isLatest() else { return }
            watch.availability.publish(availability)
            if let data, !watch.data.isEmpty { watch.data.publish(data) }
        } catch {
            logError("reading \(nid) failed: \(error)")
            guard isLatest() else { return }
            watch.hasFailed = true
            watch.metadata.fail(error)
            watch.linked.fail(error)
            watch.availability.fail(error)
            // who follows the data has its availability already, and can show the rest without it
            if let url = watch.availability.latest?.url, watch.data.latest?.url != url {
                watch.data.publish(.unavailable(url: url, problem(error)))
            }
        }
    }

    /// Has the texts downloaded that these labels lack. Nothing waits for them: the label shows its
    /// id until its text comes (docs/storage-sync/labels-and-system-nodes.md).
    private func askForTexts(of labels: some Sequence<GraphLabel>) {
        let missing = Set(labels.compactMap(\.missingText)).subtracting(askedTexts)
        if missing.isEmpty { return }
        askedTexts.formUnion(missing)
        Task {
            do {
                try await store.want(missing)
            } catch LogStoreError.blobMissing {
                // only this device has the graph
            } catch {
                logWarn("can't ask for the texts of labels: \(describe(error))")
                askedTexts.subtract(missing)
            }
        }
    }

    // MARK: Data

    /// Whether the node's data is on this device, and the data itself if someone follows it. A node
    /// without data has none.
    private func data(
        of nid: NID, _ current: NodeData, _ watch: NodeWatch
    ) async -> (DataAvailability, DataUpdate?) {
        if watch.download?.hash != current.missingFile { watch.download = nil }
        let generation = watch.generation
        switch current {
        case .none:
            return (.noData, nil)
        case .content(let hash, _, let inline?):
            // where a file would be: it only tells this data from other data
            let url = store.blobs.url(for: hash)
            do {
                return (.availableLocally(url), .content(LocalData(try hash.checked(inline)), url: url))
            } catch {
                // no download helps: it is here, and damaged
                return (.availableLocally(url), .unavailable(url: url, problem(error)))
            }
        case .content(let hash, let size, nil):
            let url = store.blobs.url(for: hash)
            if await isIntact(hash, watch) {
                watch.download = nil
                if watch.data.isEmpty { return (.availableLocally(url), nil) }
                if case .content(_, url)? = watch.data.latest {
                    return (.availableLocally(url), watch.data.latest)
                }
                do {
                    return (.availableLocally(url), .content(try LocalData(file: url), url: url))
                } catch {
                    // it changed, or can't be read, since it was checked
                    watch.checked = nil
                    return (.availableRemotely(url), .unavailable(url: url, problem(error)))
                }
            }
            let mayDownload: Bool
            do {
                mayDownload = try await self.mayDownload(hash, size, watch)
            } catch {
                return (.availableRemotely(url), .unavailable(url: url, problem(error)))
            }
            // a refresh that isn't the latest may have read earlier data
            if watch.data.isEmpty || watch.generation != generation { return (.availableRemotely(url), nil) }
            if !mayDownload { return (.availableRemotely(url), .offered(url: url, size: size)) }
            let download = watch.download ?? self.download(hash, for: nid)
            watch.download = download
            switch download.state {
            case .coming: return (.availableRemotely(url), .pending(url: url))
            case .failed(let problem): return (.availableRemotely(url), .unavailable(url: url, problem))
            case .arrived:
                let problem = DataProblem(
                    "The data was downloaded, but its file is missing or damaged again "
                        + "(\(LogStoreError.blobMissing(hash)))")
                return (.availableRemotely(url), .unavailable(url: url, problem))
            }
        case .conflict(let versions):
            let url = store.blobs.url(for: versions.compactMap(\.content.hash).min()!)
            let problem = DataProblem(
                "The data of \(nid) is in conflict between "
                    + "\(Set(versions.map(\.content.hash)).count) versions (data-conflict)"
            )
            return (.availableRemotely(url), .unavailable(url: url, problem))
        }
    }

    /// Large data waits for the user, unless it was asked for before, also in an earlier run of the app.
    private func mayDownload(_ hash: ContentHash, _ size: UInt64, _ watch: NodeWatch) async throws -> Bool {
        if size <= automaticDownloadLimit || watch.download != nil { return true }
        // of a graph that isn't synced, the download says at once that the file is lost
        if try await store.mode() == .local { return true }
        return try await store.want(for: hash)?.reasons.contains(.client) == true
    }

    /// Asks for the blob, and refreshes the node whenever something is new about that.
    private func download(_ hash: ContentHash, for nid: NID) -> Download {
        let download = Download(hash)
        download.task = Task { [weak self, id = download.id, downloads] in
            for await state in downloads.follow(hash) {
                await self?.note(state, of: id, for: nid)
            }
        }
        return download
    }

    private func note(_ state: DataDownload, of id: UUID, for nid: NID) async {
        guard let download = watches[nid]?.download, download.id == id else { return }
        download.state = state
        await refresh(nid)
    }

    /// Whether the blob is on this device with the content that its name says. The file is hashed once
    /// for as long as it stays the same file (``FileIdentity``), not at every refresh.
    private func isIntact(_ hash: ContentHash, _ watch: NodeWatch) async -> Bool {
        guard let file = FileIdentity(store.blobs.url(for: hash)) else { return false }
        if let checked = watch.checked, checked.hash == hash, checked.file == file {
            return checked.isIntact
        }
        let isIntact = await isIntact(hash)
        watch.checked = (hash, file, isIntact)
        return isIntact
    }

    /// One that can't be read counts as absent, as a damaged one does.
    private func isIntact(_ hash: ContentHash) async -> Bool {
        let blobs = store.blobs
        return await Task.detached { (try? blobs.isIntact(hash)) ?? false }.value
    }
}

/// The streams of one watched node. Only used on the repository's actor.
private final class NodeWatch {
    let metadata = Broadcast<Node<NoAugmentation>>()
    let linked = Broadcast<LinkedNode>()
    let availability = Broadcast<DataAvailability>()
    let data = Broadcast<DataUpdate>()

    /// Incremented by each refresh, so that only the latest one publishes.
    var generation = 0
    /// Whether the last reading failed, and nothing is about to read the node again.
    var hasFailed = false
    /// The last check of whether the data's blob is intact.
    var checked: (hash: ContentHash, file: FileIdentity, isIntact: Bool)?

    /// Of the data's blob, while it is needed and isn't here.
    var download: Download?

    var isUnused: Bool { metadata.isEmpty && linked.isEmpty && availability.isEmpty && data.isEmpty }

    /// Removes the stream with this id, whichever broadcast it follows.
    func remove(_ id: UUID) {
        metadata.remove(id)
        linked.remove(id)
        availability.remove(id)
        data.remove(id)
    }
}

/// Gives every node without its edges, for a value that depends only on its data.
private actor NodesWithoutEdges: NodeUpdatesSource {
    let repository: LogGraphRepository

    init(repository: LogGraphRepository) { self.repository = repository }

    func metadataUpdates(for nid: NID) -> sending NodeUpdates<Node<NoAugmentation>> {
        let (stream, continuation) = AsyncThrowingStream<Node<NoAugmentation>, any Error>.makeStream()
        continuation.yield(Node(id: nid, outgoing: [:], incoming: [:]))
        return NodeUpdates(keepAlive: nil, values: stream)
    }

    func dataAvailabilityUpdates(for nid: NID) async throws -> sending NodeUpdates<DataAvailability> {
        try await repository.dataAvailabilityUpdates(for: nid)
    }

    func dataUpdates(for nid: NID) async throws -> sending NodeUpdates<DataUpdate> {
        try await repository.dataUpdates(for: nid)
    }
}

/// Goes on until nobody has it any more. Only used on the repository's actor.
private final class Download {
    let id = UUID()
    let hash: ContentHash
    var state = DataDownload.coming
    var task: Task<Void, Never>?

    init(_ hash: ContentHash) { self.hash = hash }
    deinit { task?.cancel() }
}

private extension NodeData {
    /// The blob that the data is in, if it is in one.
    var missingFile: ContentHash? {
        if case .content(let hash, _, nil) = self { hash } else { nil }
    }
}

private extension EdgeLabel {
    /// A label that is only a text means the plain labels that have it.
    var identityOrPlain: GraphLabel.Identity { identity ?? .plain(text: text) }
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

private extension LinkedNode {
    init(_ summary: NodeSummary) {
        self.init(
            tags: Set(summary.tags.map { EdgeLabel($0) }), isInConflict: summary.isInConflict,
            isReappearedStub: summary.isReappearedStub)
    }
}

private extension Node<NoAugmentation> {
    init(_ view: NodeView) {
        // working out what a label is shown by takes long, and many edges can have the same
        func transitions(_ edges: Set<NodeView.Edge>) -> [EdgeLabel: Set<NID>] {
            Dictionary(grouping: edges, by: \.label.id).values.reduce(into: [:]) {
                $0[EdgeLabel($1[0].label), default: []].formUnion($1.map(\.node.nid))
            }
        }
        self.init(
            id: view.node.nid,
            outgoing: transitions(view.outgoing),
            incoming: transitions(view.incoming),
            facts: NodeFacts(
                neighborsModified: Dictionary(
                    uniqueKeysWithValues: view.neighborsModified.map { ($0.key.nid, Date($0.value)) }),
                conflict: view.conflict.map { DataConflict($0) },
                nameConflicts: view.nameConflicts.map { DataConflict($0) },
                isReappearedStub: view.isReappearedStub,
                isDeleted: !view.exists
            )
        )
    }
}
