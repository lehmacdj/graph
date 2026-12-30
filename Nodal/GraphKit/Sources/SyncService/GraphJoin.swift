import Foundation
import GraphLogStore
import GraphStore
import GraphSync

/// A graph that is in a bucket.
public struct FoundGraph: Hashable, Sendable {
    public let graph: GraphID
    public let remote: RemoteOptions

    public init(_ graph: GraphID, at remote: RemoteOptions) {
        self.graph = graph
        self.remote = remote
    }
}

extension ServiceContext {
    /// The buckets whose credentials this device has, without a prefix, so that a user who joins a
    /// graph needs to type nothing. This reads no secret.
    public func knownBuckets() throws -> [RemoteOptions] {
        // Without it, only a region can be missing.
        let configuration = (try? configuration.load()) ?? ServiceConfiguration()
        return try credentials.buckets().sorted { $0.account < $1.account }.map {
            configuration.remote(SyncRemote(endpoint: $0.endpoint, bucket: $0.bucket, prefix: ""))
        }
    }
}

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

    /// Those under the prefix, and under each prefix one level below.
    public func graphsAndBelow() async throws -> [FoundGraph] {
        try await setup.graphsAndBelow(in: bucket).map { found in
            var remote = remote
            remote.prefix = found.remote.prefix
            return FoundGraph(found.graph, at: remote)
        }
    }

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
        return try await context.configuration.change({ configuration in
            let joining = try await setup.checkJoin(
                graph, at: directory, in: bucket, code: code, options: context.storeOptions)
            try Task.checkCancellation()
            var entry = ConfiguredGraph(graph, remote: remote)
            let old = configuration.graph(directory: path)
            switch joining {
            case .device(let store):
                try configuration.checkNothingWaitsElsewhere(try await store.syncState(), directory)
                guard let old else { break }
                try old.graph.checkNothingWaits(directory)
                guard old.graphID == graph else {
                    throw ServiceError.entryOfAnotherGraph(old, holds: graph)
                }
                (entry.pausedSince, entry.recoveries) = (old.pausedSince, old.recoveries)
            case .free:
                // The graph that was here can be at another path now, where it would otherwise go on
                // syncing with the place that it was to leave. An entry that asks for nothing says
                // nothing of the new graph.
                if let old, old.origin != nil { throw ServiceError.noGraphOfEntry(old) }
            }
            let losses = configuration.losses(path, replacedBy: remote)
            configuration.set(GraphConfiguration(directory: path, entry))
            return (joining, losses)
        }, then: { joining, losses in
            switch joining {
            case .device(let store): return (store, false, losses)
            case .free(let key):
                // The entry comes first. Otherwise an old one could stay beside the new graph after
                // a stop here, and lead it to the graph that was here before. And nobody changes the
                // entry until the graph is there, such as a join of another one into the directory.
                try context.configuration.flush()
                let store = try await setup.create(
                    graph, key: key, at: directory, options: context.storeOptions)
                return (store, true, losses)
            }
        })
    }
}
