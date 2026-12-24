import Foundation
import GraphEncryption
import GraphLogStore
import GraphStore

/// Where a device keeps the keys of its graphs: the Keychain, and memory in
/// tests.
public protocol GraphKeyStore: Sendable {
    /// What is stored for the graph, by the key id that each item is filed
    /// under. The items aren't checked.
    func items(of graph: GraphID) async throws -> [KeyID: Data]
}

public actor InMemoryGraphKeyStore: GraphKeyStore {
    private var items: [GraphID: [KeyID: Data]] = [:]

    public init(_ keys: GraphKeys...) {
        for keys in keys { items[keys.graph, default: [:]][keys.id] = keys.key.bytes }
    }

    public func items(of graph: GraphID) -> [KeyID: Data] { items[graph] ?? [:] }

    /// Files bytes under an id, whether or not they belong there; nil removes
    /// the item.
    public func set(_ bytes: Data?, graph: GraphID, id: KeyID) {
        items[graph, default: [:]][id] = bytes
    }
}

/// Finds the key of a graph (docs/storage-sync-next/encryption.md, Finding the
/// key). Nothing may be read from the graph's place in the bucket with another
/// key: everything there would look like junk, and the engine writes a new
/// directory over a junk one.
struct KeyFinder {
    let store: LogStore
    let keyStore: any GraphKeyStore
    let bucket: any ObjectStore
    let prefix: String
    let retries: RetryPolicy

    /// The key that has opened an object of the graph, now or when it was
    /// recorded, or the only one if the bucket has nothing of the graph.
    func find() async throws -> GraphKeys {
        let state = try await store.syncState()
        let items = try await keyStore.items(of: state.graph)
        func keys(_ id: KeyID) throws -> GraphKeys {
            guard let item = items[id] else { throw KeyProblem.needed }
            return try GraphKeys(graph: state.graph, storedKey: item, id: id)
        }
        if let id = state.key { return try keys(id) }

        let root = RemoteGraph.root(of: state.graph, prefix: prefix)
        var lacksKey = false
        var candidates: [ObjectName] = [.directory]
        for folder in ["devices/v1/", "ops/v1/", "blobs/v1/", nil] {
            for name in candidates {
                do {
                    guard let id = try await open(name, at: root, keys) else { continue }
                    try await store.recordKey(id.id)
                    return id
                } catch KeyProblem.needed {
                    // The directory says which key it is, and no other is tried.
                    if name == .directory { throw KeyProblem.needed }
                    lacksKey = true
                }
            }
            guard let folder else { break }
            // Any other object does, best a small one.
            candidates = try await bucket.list(
                prefix: root + folder, delimiter: nil, startAfter: nil, continuationToken: nil,
                maxKeys: 100
            ).objects.sorted { $0.size < $1.size }
                .compactMap { ObjectName(path: String($0.key.dropFirst(root.count))) }
                .filter { $0 != .directory }.prefix(3).map(\.self)
        }
        if lacksKey { throw KeyProblem.needed }
        let first = try await bucket.list(
            prefix: root, delimiter: nil, startAfter: nil, continuationToken: nil, maxKeys: 1)
        guard first.objects.isEmpty else { throw KeyProblem.nothingOpens }
        let valid = items.keys.compactMap { try? keys($0) }
        guard valid.count <= 1 else { throw KeyProblem.ambiguous }
        guard let only = valid.first else {
            for id in items.keys { _ = try keys(id) }  // names a damaged one
            throw KeyProblem.needed
        }
        try await store.recordKey(only.id)
        return only
    }

    /// The key of the object, if it opens with it; nil if it is gone or junk.
    private func open(
        _ name: ObjectName, at root: String, _ keys: (KeyID) throws -> GraphKeys
    ) async throws -> GraphKeys? {
        let limit = name.kind == .segment || name.kind == .blob
            ? RemoteGraph.partSize : RemoteGraph.recordLimit
        for attempt in 1...2 {
            guard case .object(let object) = try await bucket.get(
                root + name.path, unless: nil, limit: limit)
            else { return nil }
            do {
                let header = try EnvelopeHeader(of: object.data, expecting: name.kind)
                let found = try keys(header.keyID)
                let content = try found.open(object.data, as: name)
                guard name == .directory,
                    case .junk = DeviceDirectory.read(content, graph: found.graph)
                else { return found }
            } catch is JunkObject {}
            if attempt == 1 { try await retries.pause(1) }
        }
        return nil
    }
}

/// Why the engine doesn't know the graph's key.
enum KeyProblem: Error, Equatable, CustomStringConvertible {
    case needed
    case ambiguous
    case nothingOpens

    var description: String {
        switch self {
        case .needed:
            "this device doesn't have the graph's key yet; it arrives through iCloud Keychain from "
                + "a device that syncs the graph (key-needed)"
        case .ambiguous:
            "This device's Keychain has several keys for this graph, and nothing in the bucket "
                + "tells which one is right (ambiguous-graph-key)"
        case .nothingOpens:
            "The bucket has objects of this graph, but those that were tried are damaged, so the "
                + "graph's key can't be told from them (no-usable-object)"
        }
    }
}
