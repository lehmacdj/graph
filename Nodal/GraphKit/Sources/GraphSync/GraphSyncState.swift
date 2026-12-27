import Foundation
import GraphLogStore

/// How far a graph is synced, in short, for whoever shows it all the time. It is cheap
/// enough to read again after every change; `LogStore.syncStatus` has the rest.
public struct GraphSyncState: Sendable, Equatable {
    /// False for a graph that only this device has.
    public var isSynced: Bool
    /// When this device last wrote its status into the bucket, after everything it had sent
    /// by then. Nil if it never has.
    public var lastSynced: Date?
    /// How many changes aren't sent, up to `LogStore.mostUnsentCounted`.
    public var unsent: Int
    /// Since when the user has paused the graph.
    public var pausedSince: Date?
    /// Of recoveries that keep the graph from syncing.
    public var recoveries: [RecoveryMark]
    public var isRetired: Bool
    /// Why the engine doesn't get on. It stays until the same work succeeds.
    public var lastError: String?

    /// - Parameter entry: how the graph is configured, or nil if it isn't.
    public init(of store: LogStore, _ entry: ConfiguredGraph?) async throws {
        let state = try await store.syncState()
        isSynced = state.mode == .synced
        lastSynced = try await store.devices().first { $0.device == state.device }.map {
            Date(timeIntervalSince1970: Double($0.seen) / 1_000)
        }
        unsent = isSynced ? try await store.unsentChanges().count : 0
        pausedSince = entry?.pausedSince
        recoveries = entry?.recoveries ?? []
        isRetired = state.isRetired
        lastError = state.lastError
    }
}
