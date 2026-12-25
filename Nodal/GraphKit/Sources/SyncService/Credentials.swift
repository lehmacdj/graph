import Foundation
import GraphEncryption
import GraphStore
import GraphSync
import Security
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

    /// The options that name it on a command line.
    var arguments: String {
        "--endpoint \(shellQuoted(endpoint)) --bucket \(shellQuoted(bucket))"
    }
}

/// Where the object-storage credentials are kept, for each bucket.
public protocol CredentialStore: Sendable {
    /// nil if none are stored. Only engines read the secret.
    func load(for bucket: BucketID) throws -> S3Credentials?
    /// The access key id of the stored credentials, without reading the
    /// secret (to show it); nil if none are stored.
    func accessKeyID(for bucket: BucketID) throws -> String?
    func save(_ credentials: S3Credentials, for bucket: BucketID) throws
    /// Removes stored credentials; not an error if there are none.
    func delete(for bucket: BucketID) throws
}

/// The credentials of a bucket as one generic password in the data protection keychain
/// (docs/storage-sync-next/commands-and-configuration.md, Credentials): the service
/// `io.github.lehmacdj.graph-syncd`, the bucket as the account, the access key id
/// as the generic attribute and the secret as the data, accessible after the first
/// unlock on this device only, in the access group that Nodal (iOS and Mac Catalyst) and
/// `graph-syncd.app` share through their `keychain-access-groups`
/// entitlement. A program without the group in its entitlements gets
/// `errSecMissingEntitlement`.
public struct KeychainCredentialStore: CredentialStore {
    public static let defaultService = "io.github.lehmacdj.graph-syncd"
    /// `$(AppIdentifierPrefix)io.github.lehmacdj.graph`.
    public static let sharedAccessGroup = "YJTZ9H869C.io.github.lehmacdj.graph"

    /// The item every program uses.
    public static let shared = KeychainCredentialStore()

    public var service: String
    public var accessGroup: String

    public init(service: String = defaultService, accessGroup: String = sharedAccessGroup) {
        self.service = service
        self.accessGroup = accessGroup
    }

    private func baseQuery(_ bucket: BucketID) -> [CFString: Any] {
        [
            kSecClass: kSecClassGenericPassword,
            kSecAttrService: service,
            kSecAttrAccount: bucket.account,
            kSecAttrAccessGroup: accessGroup,
            // Ignored on iOS and Mac Catalyst; graph-syncd.app on macOS
            // needs it to leave the file-based login keychain alone.
            kSecUseDataProtectionKeychain: true,
        ]
    }

    private func copyItem(_ bucket: BucketID, withData: Bool) throws -> [CFString: Any]? {
        var query = baseQuery(bucket)
        query[kSecReturnAttributes] = true
        query[kSecReturnData] = withData
        query[kSecMatchLimit] = kSecMatchLimitOne
        var result: CFTypeRef?
        let status = SecItemCopyMatching(query as CFDictionary, &result)
        if status == errSecItemNotFound { return nil }
        guard status == errSecSuccess else {
            throw ServiceError.keychain(operation: "read the credentials", status: status)
        }
        guard let item = result as? [CFString: Any] else {
            throw ServiceError.keychain(
                operation: "read the credentials", status: errSecInvalidItemRef)
        }
        return item
    }

    public func load(for bucket: BucketID) throws -> S3Credentials? {
        guard let item = try copyItem(bucket, withData: true) else { return nil }
        guard let id = Self.accessKeyID(item),
            let data = item[kSecValueData] as? Data,
            let secret = String(data: data, encoding: .utf8)
        else {
            throw ServiceError.keychain(
                operation: "read the credentials", status: errSecInvalidItemRef)
        }
        return S3Credentials(accessKeyID: id, secretAccessKey: secret)
    }

    public func accessKeyID(for bucket: BucketID) throws -> String? {
        try copyItem(bucket, withData: false).flatMap(Self.accessKeyID)
    }

    private static func accessKeyID(_ item: [CFString: Any]) -> String? {
        (item[kSecAttrGeneric] as? Data).flatMap { String(data: $0, encoding: .utf8) }
    }

    public func save(_ credentials: S3Credentials, for bucket: BucketID) throws {
        try delete(for: bucket)
        var item = baseQuery(bucket)
        item[kSecAttrGeneric] = Data(credentials.accessKeyID.utf8)
        item[kSecValueData] = Data(credentials.secretAccessKey.utf8)
        item[kSecAttrLabel] = "graph-syncd object storage"
        // Readable by the launch agent and by background refresh after the
        // first unlock; never carried to another device.
        item[kSecAttrAccessible] = kSecAttrAccessibleAfterFirstUnlockThisDeviceOnly
        let status = SecItemAdd(item as CFDictionary, nil)
        guard status == errSecSuccess else {
            throw ServiceError.keychain(operation: "store the credentials", status: status)
        }
    }

    public func delete(for bucket: BucketID) throws {
        let status = SecItemDelete(baseQuery(bucket) as CFDictionary)
        guard status == errSecSuccess || status == errSecItemNotFound else {
            throw ServiceError.keychain(operation: "remove the credentials", status: status)
        }
    }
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

    public func delete(for bucket: BucketID) throws { try file.change { $0[bucket.account] = nil } }
}

/// Credentials in memory, for tests.
public final class InMemoryCredentialStore: CredentialStore {
    private let stored = Mutex<[BucketID: S3Credentials]>([:])

    public init() {}

    public func load(for bucket: BucketID) -> S3Credentials? { stored.withLock { $0[bucket] } }
    public func accessKeyID(for bucket: BucketID) -> String? { load(for: bucket)?.accessKeyID }
    public func save(_ credentials: S3Credentials, for bucket: BucketID) {
        stored.withLock { $0[bucket] = credentials }
    }
    public func delete(for bucket: BucketID) { stored.withLock { $0[bucket] = nil } }
}

/// The keys of graphs in a JSON file that only its owner can read, for tests and for builds
/// that are run directly (`--keys-file <file>`).
struct FileGraphKeyStore: GraphKeyStore {
    /// By the graph's id and the key's, in hexadecimal.
    private let file: LockedFile<[String: [String: Data]]>

    init(url: URL) {
        file = LockedFile(url: url, empty: [:], mode: 0o600)
    }

    func items(of graph: GraphID) throws -> [KeyID: Data] {
        let items = try file.load()[graph.hex] ?? [:]
        return Dictionary(
            items.compactMap { id, key in KeyID(hex: id).map { ($0, key) } },
            uniquingKeysWith: { first, _ in first })
    }

    func add(_ keys: GraphKeys) throws {
        try file.change { $0[keys.graph.hex, default: [:]][keys.id.hex] = keys.key.bytes }
    }
}
