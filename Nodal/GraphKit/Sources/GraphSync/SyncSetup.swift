import Foundation
import GraphEncryption
import GraphLogStore
import GraphStore

/// What a program does to begin syncing a graph with a bucket, before an engine
/// goes on (docs/storage-sync/encryption.md, Keys when a graph is first
/// synced, joined or merged). A refusal throws, and changes nothing. Stopped
/// anywhere, it can be called again.
///
/// The configuration is for the caller to write.
public struct SyncSetup: Sendable {
    /// As the configuration will name it.
    public var remote: SyncRemote
    public var keys: any GraphKeyStore
    var retries: RetryPolicy

    public init(
        remote: SyncRemote, keys: any GraphKeyStore, retries: RetryPolicy = .standard
    ) {
        self.remote = remote
        self.keys = keys
        self.retries = retries
    }

    // MARK: Adding a graph

    public enum Added: Sendable, Equatable {
        /// The engine sends the graph next. If nobody could look into the bucket,
        /// this says why. Then the engine finds out whether the graph is there.
        case switched(couldNotLook: String?)
        /// Nothing changed. If the graph syncs with another bucket, the engine says
        /// `remote-changed`.
        case alreadySynced
    }

    /// Makes a local graph synced, unless the bucket holds it already.
    /// - Parameter bucket: the one that `remote` names, or nil if there are no
    ///   credentials for it yet.
    /// - Parameter isBegun: whether something syncs with it already, so that it isn't made.
    public func add(
        _ store: LogStore, to bucket: (any ObjectStore)?, isBegun: Bool = false
    ) async throws -> Added {
        let state = try await store.syncState()
        if state.mode == .synced { return .alreadySynced }
        if let maintenance = state.maintenance { throw GraphStoreError.inMaintenance(maintenance) }
        var failure: String?
        if let bucket {
            if !isBegun { try await bucket.create() }
            var found: GraphAlreadyExists.Found?
            do {
                found = try await look(for: state.graph, in: bucket)
            } catch {
                try rethrowCancellation(error)
                failure = describe(error)
            }
            if let found {
                throw GraphAlreadyExists(
                    graph: state.graph, remote: remote, directory: store.directory, found: found)
            }
        }
        let key = try await keyToSeal(state.graph)
        return try await store.switchToSynced(with: remote, key: key)
            ? .switched(couldNotLook: failure) : .alreadySynced
    }

    /// What is in the graph's place, or nil if it is empty.
    private func look(
        for graph: GraphID, in bucket: any ObjectStore
    ) async throws -> GraphAlreadyExists.Found? {
        let root = RemoteGraph.root(of: graph, prefix: remote.prefix)
        if try await RemoteGraph.isEmpty(root, in: bucket) { return nil }
        do {
            // Only for what the error says.
            let directory = try await bucket.head(root + ObjectName.directory.path)
            return directory == nil ? .noDirectory : .graph
        } catch {
            try rethrowCancellation(error)
            return .graph
        }
    }

    /// The key that is stored for the graph, such as by a device that has added
    /// another copy of it, or a new one. It is stored before anything can be sealed
    /// with it. If the program stops then, the next call finds it. Two copies can
    /// each have stored one so. Then every device takes the same of them, and if
    /// the bucket has something sealed with the other, the first-sync check stops.
    private func keyToSeal(_ graph: GraphID) async throws -> KeyID {
        let stored = try GraphKeys.valid(among: try await keys.items(of: graph), of: graph)
        if let first = stored.first { return first.id }
        let new = GraphKeys(graph: graph, key: try .random())
        try await keys.store(new)
        return new.id
    }

    // MARK: Joining a graph

    /// The ids of the graphs that the bucket has under the prefix, as the names of the objects
    /// say. Whether one can be joined is for `find`.
    public func graphs(in bucket: any ObjectStore) async throws -> [GraphID] {
        try await names(in: bucket).compactMap(\.graph)
    }

    /// The same, with the graphs under each prefix that is one level below this one, for a user who
    /// hasn't named a prefix. What lies deeper isn't looked at, since a bucket can hold anything.
    public func graphsAndBelow(
        in bucket: any ObjectStore
    ) async throws -> [(graph: GraphID, remote: SyncRemote)] {
        let names = try await names(in: bucket)
        var found = names.compactMap { name in name.graph.map { (graph: $0, remote: remote) } }
        for name in names where name.graph == nil && !name.text.isEmpty {
            var below = self
            below.remote.prefix = (remote.prefix.isEmpty ? "" : remote.prefix + "/") + name.text
            found += try await below.graphs(in: bucket).map { ($0, below.remote) }
        }
        return found
    }

    /// The names that are like directories under the prefix.
    private func names(
        in bucket: any ObjectStore
    ) async throws -> [(text: String, graph: GraphID?)] {
        let start = remote.prefix.isEmpty ? "" : remote.prefix + "/"
        return try await bucket.listAll(prefix: start, delimiter: "/").commonPrefixes.map {
            let name = String($0.dropFirst(start.count).dropLast())
            return (name, GraphID(hex: name).flatMap { $0.hex == name ? $0 : nil })
        }
    }

    /// What a join finds.
    public enum Joining: Sendable {
        /// Another call has made the device. Its join goes on if it hasn't ended.
        case device(LogStore)
        /// `create` makes the device, with this key of the graph.
        case free(KeyID)
    }

    /// Checks whether a directory can become a new device of a graph that is in the
    /// bucket. The configuration has to name the graph before `create`.
    /// - Parameter directory: missing or empty, or with a device of the same graph.
    /// - Parameter code: as for `find`.
    public func checkJoin(
        _ graph: GraphID, at directory: URL, in bucket: any ObjectStore, code: String? = nil,
        options: LogStore.Options
    ) async throws -> Joining {
        if let store = try await joined(graph, at: directory, options) {
            if code != nil { _ = try await find(graph, in: bucket, code: code) }
            return .device(store)
        }
        return .free(try await find(graph, in: bucket, code: code))
    }

    /// Creates the new device. The engine then reads the history. Until
    /// `LogStore.historyProgress` is nil, the graph is incomplete, and can't be written.
    public func create(
        _ graph: GraphID, key: KeyID, at directory: URL, options: LogStore.Options
    ) async throws -> LogStore {
        do {
            return try LogStore.create(
                at: directory, mode: .synced, graph: graph, remote: remote, key: key,
                isJoining: true, options: options)
        } catch let error as GraphStoreError {
            // Another program was faster, perhaps with the same join.
            guard case .alreadyExists = error,
                let store = try await joined(graph, at: directory, options)
            else { throw error }
            return store
        }
    }

    /// The device of this graph with this bucket that is there, or nil if the
    /// directory is free. Throws if it holds anything else.
    private func joined(
        _ graph: GraphID, at directory: URL, _ options: LogStore.Options
    ) async throws -> LogStore? {
        if try LogStore.isFree(directory) { return nil }
        guard LogStore.isGraph(directory) else {
            throw SyncSetupError.directoryNotEmpty(directory)
        }
        let store = try LogStore(at: directory, options: options)
        let state = try await store.syncState()
        // Before the first-sync check has ended, it may be only a copy.
        guard state.mode == .synced, state.graph == graph, state.remote == remote,
            !state.isFirstSyncPending
        else { throw SyncSetupError.mergeNeeded(directory, graph) }
        if state.isRetired { throw LogStoreError.retiredDevice }
        return store
    }

    /// Makes sure that the graph is in the bucket and that this device has its key,
    /// as a join and a merge need it.
    /// - Parameter code: the graph's key code, if the key store may lack the key.
    ///   The key is stored once it has opened the graph's directory.
    /// - Returns: the key that opens the graph's directory.
    public func find(
        _ graph: GraphID, in bucket: any ObjectStore, code: String? = nil
    ) async throws -> KeyID {
        let given = try code.map { GraphKeys(graph: graph, key: try GraphKey(code: $0)) }
        let found: KeyID
        do {
            found = try await findOnce(graph, in: bucket, given)
        } catch let error as SyncSetupError {
            switch error {
            case .invalidDirectory, .keyNotHere, .wrongKeyCode:
                // The download may have been damaged.
                try await retries.pause(1)
                found = try await findOnce(graph, in: bucket, given)
            default: throw error
            }
        }
        if let given, try await keys.items(of: graph)[given.id] != given.key.bytes {
            try await keys.store(given)
        }
        return found
    }

    private func findOnce(
        _ graph: GraphID, in bucket: any ObjectStore, _ given: GraphKeys?
    ) async throws -> KeyID {
        let name = RemoteGraph.root(of: graph, prefix: remote.prefix) + ObjectName.directory.path
        func invalid(_ reason: String) -> SyncSetupError {
            .invalidDirectory(graph, object: name, reason: reason)
        }
        switch try await bucket.get(name, unless: nil, limit: RemoteGraph.recordLimit) {
        case .absent, .unchanged: throw SyncSetupError.graphNotFound(graph, remote)
        case .tooLarge(let info): throw invalid("It is larger than 1 MiB (\(info.size) bytes)")
        case .object(let object):
            do {
                guard object.data.count >= EnvelopeHeader.shortestObject else {
                    throw JunkObject.tooShort(length: object.data.count)
                }
                let id = try EnvelopeHeader(of: object.data, expecting: .directory).keyID
                let found: GraphKeys
                if let given {
                    guard given.id == id else {
                        throw SyncSetupError.wrongKeyCode(graph, needed: id)
                    }
                    found = given
                } else {
                    guard let item = try await keys.items(of: graph)[id] else {
                        throw SyncSetupError.keyNotHere(graph, id)
                    }
                    found = try GraphKeys(graph: graph, storedKey: item, id: id)
                }
                let content = try found.open(object.data, as: .directory)
                switch DeviceDirectory.read(content, graph: graph) {
                case .valid: return id
                case .newerVersion(let number): throw NewerRemoteFormat.directory(number)
                case .junk(let reason): throw invalid(reason)
                }
            } catch let junk as JunkObject {
                throw invalid(junk.description)
            }
        }
    }
}

extension GraphKeyStore {
    fileprivate func store(_ new: GraphKeys) async throws {
        do {
            try await add(new)
        } catch {
            try rethrowCancellation(error)
            throw SyncSetupError.keyNotStored(reason: describe(error))
        }
    }

    /// Stores the key of a graph that is on this device from its code. The bucket isn't
    /// needed for it, since the graph's database has recorded which key it is.
    public func store(code: String, of graph: GraphID, needed id: KeyID) async throws {
        let given = GraphKeys(graph: graph, key: try GraphKey(code: code))
        guard given.id == id else { throw SyncSetupError.wrongKeyCode(graph, needed: id) }
        try await store(given)
    }
}

/// Why a graph can't begin to sync. Nothing was changed.
public enum SyncSetupError: Error, Equatable, CustomStringConvertible, LocalizedError {
    case keyNotStored(reason: String)
    case graphNotFound(GraphID, SyncRemote)
    case invalidDirectory(GraphID, object: String, reason: String)
    case keyNotHere(GraphID, KeyID)
    /// The code is that of another key, or of this key for another graph.
    case wrongKeyCode(GraphID, needed: KeyID)
    /// The directory holds a graph.
    case mergeNeeded(URL, GraphID)
    /// The directory holds something else.
    case directoryNotEmpty(URL)

    public var description: String {
        switch self {
        case .keyNotStored(let reason):
            "The graph's key couldn't be stored, so nothing was changed: \(reason) (key-not-stored)"
        case .graphNotFound(let graph, let remote):
            "Graph \(graph.hex) has nothing at \(remote) (graph-not-found): check the id (ge sync "
                + "status on a device that syncs it shows it), or wait for a syncing device to "
                + "repair a temporarily missing directory"
                + (remote.prefixAdvice.map { ". \($0)" } ?? "")
        case .invalidDirectory(let graph, let object, let reason):
            "The list of the devices of graph \(graph.hex) in the bucket (\(object)) is damaged or "
                + "invalid; wait for a syncing device to repair it (invalid-directory): \(reason)"
        case .keyNotHere(let graph, let key):
            "This device's Keychain has no key for graph \(graph.hex) yet (key-not-here); it "
                + "arrives through iCloud Keychain, so check that iCloud Keychain is on here and on "
                + "a device that syncs the graph, then try again. The key's id is \(key.hex)"
        case .wrongKeyCode(let graph, let key):
            "This key code doesn't open graph \(graph.hex) (wrong-graph-key). It belongs to another "
                + "graph, or to another copy of this one: check the code and the graph's id. The "
                + "graph's key has the id \(key.hex)"
        case .mergeNeeded(let directory, let graph):
            "\(directory.path) holds a graph already. Joining would merge it into graph "
                + "\(graph.hex), which can't be undone: give --merge to do that (merge-needed)"
        case .directoryNotEmpty(let directory):
            "\(directory.path) isn't empty. A graph can be joined only into a directory that is "
                + "missing or empty (directory-not-empty)"
        }
    }

    public var errorDescription: String? { description }
}
