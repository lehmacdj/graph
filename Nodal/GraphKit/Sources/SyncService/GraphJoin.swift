import Foundation
import GraphLogStore
import GraphStore
import GraphSync

/// Makes directories new devices of the graphs in a bucket
/// (docs/storage-sync-next/rebuilding-and-recovery.md, New devices). `ge sync join` and the app
/// run the same code.
public struct GraphJoin: Sendable {
    let context: ServiceContext
    let remote: RemoteOptions
    private let bucket: any ObjectStore

    /// Throws if the bucket needs credentials and has none.
    public init(from remote: RemoteOptions, _ context: ServiceContext) throws {
        try remote.checkEndpoint()
        self.context = context
        self.remote = remote
        bucket = try context.openBucket(remote)
    }

    private var setup: SyncSetup { SyncSetup(remote: remote.remote, keys: context.keys) }

    /// The ids of the graphs under the prefix.
    public func graphs() async throws -> [GraphID] { try await setup.graphs(in: bucket) }

    /// Creates the device and configures it. The engine reads the history then, and until
    /// `LogStore.historyProgress` is nil, the graph is incomplete. A refusal and a cancellation
    /// create nothing. After a crash, the same call goes on.
    /// - Parameter directory: missing or empty, or with a device of the same graph. Not in iCloud
    ///   Drive, and not on a network drive.
    /// - Parameter code: the graph's key code, if this device may lack the key.
    /// - Returns: the graph, whether this has created it, and what to say if an old entry of the
    ///   directory couldn't be read (see `ServiceConfiguration.losses`).
    @discardableResult
    public func join(
        _ graph: GraphID, at directory: URL, code: String? = nil
    ) async throws -> (store: LogStore, isNew: Bool, losses: [String]) {
        try context.places.check(directory)
        let path = realPath(directory.path)
        // As in `add`, others see the graph and its entry, or neither.
        return try await context.configuration.change { configuration in
            let isNew = try LogStore.isFree(directory)
            let store = try await setup.join(
                graph, at: directory, in: bucket, code: code, options: .service)
            // An old entry can be of a graph that was here before.
            var graph = (isNew ? nil : configuration.graph(directory: path)?.graph)
                ?? ConfiguredGraph(remote: remote)
            graph.remote = remote
            let losses = configuration.losses(path, replacedBy: remote)
            configuration.set(GraphConfiguration(directory: path, graph))
            return (store, isNew, losses)
        }
    }
}
