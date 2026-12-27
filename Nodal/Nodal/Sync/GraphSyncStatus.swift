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

    @ObservationIgnored private var tasks: [Task<Void, Never>] = []

    init(store: LogStore, configuration: ConfigurationFile) {
        // whatever comes while the state is read is one reason to read it again
        let (news, new) = AsyncStream.makeStream(of: Void.self, bufferingPolicy: .bufferingNewest(1))
        // both streams are subscribed before the first read, so that no change is missed
        let configurationChanges = DarwinNotification.observe(ConfigurationFile.changedNotification)
        tasks = [
            Task {
                let changes = await store.changes()
                new.yield()
                for await _ in changes { new.yield() }
            },
            Task { for await _ in configurationChanges { new.yield() } },
            Task { [weak self] in
                for await _ in news {
                    let result: Result<GraphSyncState, any Error>
                    do {
                        let entry = try configuration.load().graph(directory: store.directory.path)
                        result = .success(try await GraphSyncState(of: store, entry?.graph))
                    } catch {
                        result = .failure(error)
                    }
                    guard let self else { return }
                    show(result)
                }
            },
        ]
    }

    deinit {
        for task in tasks { task.cancel() }
    }

    private func show(_ result: Result<GraphSyncState, any Error>) {
        switch result {
        case .success(let new):
            if state != new { state = new }
            if problem != nil { problem = nil }
        case .failure(let error):
            problem = describe(error)
        }
    }
}
