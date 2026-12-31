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
    /// Stores a new key, filed under its id. When this returns, the key must
    /// last, since a bucket is about to be filled with what it seals.
    func add(_ keys: GraphKeys) async throws
}

public actor InMemoryGraphKeyStore: GraphKeyStore {
    private var items: [GraphID: [KeyID: Data]] = [:]

    public init(_ keys: GraphKeys...) {
        for keys in keys { items[keys.graph, default: [:]][keys.id] = keys.key.bytes }
    }

    public func items(of graph: GraphID) -> [KeyID: Data] { items[graph] ?? [:] }

    public func add(_ keys: GraphKeys) { set(keys.key.bytes, graph: keys.graph, id: keys.id) }

    /// Files bytes under an id, whether or not they belong there; nil removes
    /// the item.
    public func set(_ bytes: Data?, graph: GraphID, id: KeyID) {
        items[graph, default: [:]][id] = bytes
    }
}

/// Finds the key of a graph (docs/storage-sync-next/encryption.md, Finding the
/// key). Nothing may be read from the graph's place in the bucket with another
/// key: everything there would look like junk.
actor KeyFinder {
    private let store: LogStore
    private let keyStore: any GraphKeyStore
    private let bucket: any ObjectStore
    private let prefix: String
    private let retries: RetryPolicy

    /// If the directory is damaged, any other object says which key is right.
    /// Each call tries so many in each of these folders, after the last one that
    /// was tried there.
    static let objectsPerFolder = 4
    private static let folders = ["devices/v1/", "ops/v1/", "blobs/v1/"]
    private var lastTried: [String: String] = [:]

    init(
        store: LogStore, keyStore: any GraphKeyStore, bucket: any ObjectStore, prefix: String,
        retries: RetryPolicy
    ) {
        self.store = store
        self.keyStore = keyStore
        self.bucket = bucket
        self.prefix = prefix
        self.retries = retries
    }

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
        // First, since another device may be writing the graph's first objects.
        if try await RemoteGraph.isEmpty(root, in: bucket) {
            let valid = try GraphKeys.valid(among: items, of: state.graph)
            guard valid.count <= 1 else { throw KeyProblem.ambiguous }
            guard let only = valid.first else { throw KeyProblem.needed }
            try await store.recordKey(only.id)
            return only
        }
        // The directory says which key it is, and no other is tried.
        if let found = try await open(.directory, at: root, keys) {
            try await store.recordKey(found.id)
            return found
        }
        var lacksKey = false
        for folder in Self.folders {
            for name in try await candidates(in: folder, at: root) {
                do {
                    guard let found = try await open(name, at: root, keys) else { continue }
                    try await store.recordKey(found.id)
                    return found
                } catch KeyProblem.needed {
                    lacksKey = true
                }
            }
        }
        throw lacksKey ? KeyProblem.needed : KeyProblem.nothingOpens
    }

    /// The next objects to try in a folder. After the last ones, it begins again.
    private func candidates(in folder: String, at root: String) async throws -> [ObjectName] {
        let page = try await bucket.firstPage(
            prefix: root + folder, startAfter: lastTried[folder], maxKeys: 100)
        var names: [ObjectName] = []
        for object in page.objects {
            lastTried[folder] = object.key
            guard let name = ObjectName(path: String(object.key.dropFirst(root.count))),
                name != .directory, object.size <= Self.limit(of: name)
            else { continue }
            names.append(name)
            if names.count == Self.objectsPerFolder { return names }
        }
        if page.nextContinuationToken == nil { lastTried[folder] = nil }
        return names
    }

    /// The largest object that is fetched for this.
    private static func limit(of name: ObjectName) -> Int64 {
        name.kind == .segment || name.kind == .blob
            ? RemoteGraph.partSize : RemoteGraph.recordLimit
    }

    /// The key of the object, if it opens with it; nil if it is gone or junk.
    private func open(
        _ name: ObjectName, at root: String, _ keys: (KeyID) throws -> GraphKeys
    ) async throws -> GraphKeys? {
        for attempt in 1...2 {
            guard case .object(let object) = try await bucket.get(
                root + name.path, unless: nil, limit: Self.limit(of: name))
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

extension GraphKeys {
    /// The keys that are stored for a graph, in the order of their ids. Throws if
    /// there are only damaged items.
    static func valid(among items: [KeyID: Data], of graph: GraphID) throws -> [GraphKeys] {
        var valid: [GraphKeys] = []
        var damaged: InvalidKeyItem?
        for (id, item) in items.sorted(by: { $0.key < $1.key }) {
            do {
                valid.append(try GraphKeys(graph: graph, storedKey: item, id: id))
            } catch {
                damaged = error
            }
        }
        if valid.isEmpty, let damaged { throw damaged }
        return valid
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
                + "a device that syncs the graph. If no device has it any more, and nobody saved its key "
                + "code, make a new empty graph, sync that one, and merge this one into it with "
                + "ge sync join --merge, on every device that has this graph. Delete nothing before "
                + "that: what none of these devices holds is lost with the key (key-needed)"
        case .ambiguous:
            "This device's Keychain has several keys for this graph, and nothing in the bucket "
                + "tells which one is right (ambiguous-graph-key)"
        case .nothingOpens:
            "The bucket has objects of this graph, but those that were tried are damaged, so the "
                + "graph's key can't be told from them (no-usable-object)"
        }
    }
}
