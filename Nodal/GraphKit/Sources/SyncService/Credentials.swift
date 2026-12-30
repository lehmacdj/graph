import Foundation
import GraphEncryption
import GraphStore
import GraphSync
import Synchronization

/// A bucket, as a configuration entry names it. Graphs in one bucket share its credentials.
public struct BucketID: Hashable, Sendable {
    public var endpoint: String
    public var bucket: String

    public init(endpoint: String, bucket: String) {
        self.endpoint = endpoint
        self.bucket = bucket
    }

    /// What its credentials are stored under.
    var account: String { "\(endpoint) \(bucket)" }

    init?(account: String) {
        let parts = account.split(separator: " ", maxSplits: 1).map(String.init)
        guard parts.count == 2 else { return nil }
        self.init(endpoint: parts[0], bucket: parts[1])
    }

    /// The options that name it on a command line.
    var arguments: String {
        "--endpoint \(shellQuoted(endpoint)) --bucket \(shellQuoted(bucket))"
    }
}

/// Where the object-storage credentials are kept, for each bucket. Nothing removes any, since they
/// are those of all the user's devices.
public protocol CredentialStore: Sendable {
    /// The buckets that have some, in any order. This reads no secret.
    func buckets() throws -> [BucketID]
    /// nil if none are stored. Only engines read the secret, and what looks into the bucket itself.
    func load(for bucket: BucketID) throws -> S3Credentials?
    /// The access key id of the stored credentials, without reading the
    /// secret (to show it); nil if none are stored.
    func accessKeyID(for bucket: BucketID) throws -> String?
    func save(_ credentials: S3Credentials, for bucket: BucketID) throws
}

/// Credentials in a JSON file that only its owner can read, for tests and for builds that
/// are run directly (`--credentials-file <file>`).
public struct FileCredentialStore: CredentialStore {
    private struct Stored: Codable, Equatable {
        var accessKeyID: String
        var secretAccessKey: String
    }

    /// By `BucketID.account`.
    private let file: LockedFile<[String: Stored]>

    public init(url: URL) {
        file = LockedFile(url: url, empty: [:], mode: 0o600)
    }

    public func buckets() throws -> [BucketID] {
        try file.load().keys.compactMap(BucketID.init(account:))
    }

    public func load(for bucket: BucketID) throws -> S3Credentials? {
        try file.load()[bucket.account].map {
            S3Credentials(accessKeyID: $0.accessKeyID, secretAccessKey: $0.secretAccessKey)
        }
    }

    public func accessKeyID(for bucket: BucketID) throws -> String? {
        try load(for: bucket)?.accessKeyID
    }

    public func save(_ credentials: S3Credentials, for bucket: BucketID) throws {
        try file.change {
            $0[bucket.account] = Stored(
                accessKeyID: credentials.accessKeyID, secretAccessKey: credentials.secretAccessKey)
        }
    }
}

/// Credentials in memory, for tests.
public final class InMemoryCredentialStore: CredentialStore {
    private let stored = Mutex<[BucketID: S3Credentials]>([:])

    public init() {}

    public func buckets() -> [BucketID] { stored.withLock { Array($0.keys) } }
    public func load(for bucket: BucketID) -> S3Credentials? { stored.withLock { $0[bucket] } }
    public func accessKeyID(for bucket: BucketID) -> String? { load(for: bucket)?.accessKeyID }
    public func save(_ credentials: S3Credentials, for bucket: BucketID) {
        stored.withLock { $0[bucket] = credentials }
    }
    public func delete(for bucket: BucketID) { stored.withLock { $0[bucket] = nil } }
}

/// The keys of graphs in a JSON file that only its owner can read, for tests and for builds
/// that are run directly (`--keys-file <file>`).
public struct FileGraphKeyStore: GraphKeyStore {
    /// By the graph's id and the key's, in hexadecimal.
    private let file: LockedFile<[String: [String: Data]]>

    public init(url: URL) {
        file = LockedFile(url: url, empty: [:], mode: 0o600)
    }

    public func items(of graph: GraphID) throws -> [KeyID: Data] {
        let items = try file.load()[graph.hex] ?? [:]
        return Dictionary(
            items.compactMap { id, key in KeyID(hex: id).map { ($0, key) } },
            uniquingKeysWith: { first, _ in first })
    }

    public func add(_ keys: GraphKeys) throws {
        try file.change { $0[keys.graph.hex, default: [:]][keys.id.hex] = keys.key.bytes }
    }
}
