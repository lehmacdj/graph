//
//  GraphSyncStatus.swift
//  Nodal
//
//  Created by Devin Lehmacher on 12/26/26.
//

import Foundation
import GraphLogStore
import GraphStore
import GraphSync
import SyncService

/// How far an open graph is synced: the one place where the app learns it, on iOS and on the Mac. It
/// is read from the database and the sync configuration, whichever program changes them.
@MainActor
@Observable
final class GraphSyncStatus {
    /// Nil until it was read once.
    private(set) var state: GraphSyncState?
    /// Why the latest state couldn't be read. Then `state` is the one before.
    private(set) var problem: String?
    /// Goes up when something may have changed that ``SyncSettings/details`` hold, which are read
    /// from the whole log. The engine's progress is only in the `state`.
    private(set) var revision = 0
    @ObservationIgnored private var contents: Contents?

    /// What the `revision` goes by.
    private struct Contents: Equatable {
        var state: GraphSyncState
        var entry: GraphConfiguration?
        var version: StatusVersion
    }

    /// The graph that the store was when it was read last.
    @ObservationIgnored private var graph: GraphID?
    @ObservationIgnored private let onNewGraph: @MainActor () -> Void
    @ObservationIgnored private var tasks: [Task<Void, Never>] = []
    @ObservationIgnored private let news: AsyncStream<Void>.Continuation

    /// - Parameters:
    ///   - patience: how long an engine may take to start before the state says that none runs.
    ///   - onNewGraph: called when the graph has become another one, by a merge of whichever program.
    init(
        store: LogStore, context: ServiceContext, patience: Duration = .seconds(3),
        onNewGraph: @escaping @MainActor () -> Void = {}
    ) {
        self.onNewGraph = onNewGraph
        // whatever comes while the state is read is one reason to read it again
        let (news, new) = AsyncStream.makeStream(of: Void.self, bufferingPolicy: .bufferingNewest(1))
        self.news = new
        // all streams are subscribed before the first read, so that no change is missed
        let configurationChanges = DarwinNotification.observe(ConfigurationFile.changedNotification)
        let engineStarts = DarwinNotification.observe(SyncEngine.startedNotification)
        tasks = [
            Task {
                let changes = await store.changes()
                new.yield()
                for await _ in changes { new.yield() }
            },
            Task { for await _ in configurationChanges { new.yield() } },
            Task { for await _ in engineStarts { new.yield() } },
            Task { [weak self] in
                func read() async throws -> Contents {
                    let configuration = try context.configuration.load()
                    return Contents(
                        state: try await GraphSyncState(of: store, configuration, context),
                        entry: configuration.graph(directory: store.directory.path),
                        version: try await store.statusVersion())
                }
                // an engine that stops writes nothing
                var engine: Task<Void, Never>?
                defer { engine?.cancel() }
                for await _ in news {
                    let result: Result<Contents, any Error>
                    do {
                        var contents = try await read()
                        // the engine of an app in the background stops
                        if self?.isInBackground == true { continue }
                        self?.follow(contents.state.graph)
                        if contents.state.awaitsEngine, self?.state?.awaitsEngine != true {
                            try await Task.sleep(for: patience)
                            contents = try await read()
                            if self?.isInBackground == true { continue }
                            self?.follow(contents.state.graph)
                        }
                        if contents.state.isRunning {
                            engine?.cancel()
                            engine = Task {
                                try? await EngineLock.waitUntilFree(graph: store.directory)
                                if !Task.isCancelled { new.yield() }
                            }
                        }
                        result = .success(contents)
                    } catch is CancellationError {
                        return
                    } catch {
                        result = .failure(error)
                    }
                    guard let self else { return }
                    show(result)
                }
            },
        ]
    }

    /// While it is, the state stays as it was.
    @ObservationIgnored var isInBackground = false {
        didSet { if !isInBackground { news.yield() } }
    }

    deinit {
        for task in tasks { task.cancel() }
    }

    private func follow(_ new: GraphID?) {
        let old = graph
        graph = new
        if let old, old != new { onNewGraph() }
    }

    private func show(_ result: Result<Contents, any Error>) {
        switch result {
        case .success(var new):
            if state != new.state { state = new.state }
            if problem != nil { problem = nil }
            (new.state.activity, new.state.lastLook) = (EngineActivity(), nil)
            if new == contents { return }
            contents = new
        case .failure(let error):
            problem = describe(error)
            contents = nil
        }
        revision += 1
    }
}

extension GraphSyncState {
    /// Whether an engine should sync the graph, and none does.
    fileprivate var awaitsEngine: Bool {
        // a move or a merge that waits is what the next engine begins with
        (isSynced && !isRetired || origin != nil) && isConfigured && !isRunning
            && pausedSince == nil && recoveries.isEmpty
    }
}
