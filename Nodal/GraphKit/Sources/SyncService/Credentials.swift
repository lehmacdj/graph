import Foundation
import GraphEncryption
import GraphStore
import GraphSync
import Security
import Synchronization

/// Where the object-storage credentials are kept. One set serves every
/// configured graph (one user, one account).
public protocol CredentialStore: Sendable {
    /// nil if none are stored. Only engines read the secret.
    func load() throws -> S3Credentials?
    /// The access key id of the stored credentials, without reading the
    /// secret (to show it); nil if none are stored.
    func accessKeyID() throws -> String?
    func save(_ credentials: S3Credentials) throws
    /// Removes stored credentials; not an error if there are none.
    func delete() throws
}

/// Credentials as one generic password in the data protection keychain
/// (docs/storage-sync-next/commands-and-configuration.md, Credentials): the service
/// `io.github.lehmacdj.graph-syncd`, the access key id as the account and
/// the secret as the data, accessible after the first unlock on this device
/// only, in the access group that Nodal (iOS and Mac Catalyst) and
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

    private var baseQuery: [CFString: Any] {
        [
            kSecClass: kSecClassGenericPassword,
            kSecAttrService: service,
            kSecAttrAccessGroup: accessGroup,
            // Ignored on iOS and Mac Catalyst; graph-syncd.app on macOS
            // needs it to leave the file-based login keychain alone.
            kSecUseDataProtectionKeychain: true,
        ]
    }

    private func copyItem(withData: Bool) throws -> [CFString: Any]? {
        var query = baseQuery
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

    public func load() throws -> S3Credentials? {
        guard let item = try copyItem(withData: true) else { return nil }
        guard let account = item[kSecAttrAccount] as? String,
            let data = item[kSecValueData] as? Data,
            let secret = String(data: data, encoding: .utf8)
        else {
            throw ServiceError.keychain(
                operation: "read the credentials", status: errSecInvalidItemRef)
        }
        return S3Credentials(accessKeyID: account, secretAccessKey: secret)
    }

    public func accessKeyID() throws -> String? {
        guard let item = try copyItem(withData: false) else { return nil }
        return item[kSecAttrAccount] as? String
    }

    public func save(_ credentials: S3Credentials) throws {
        try delete()
        var item = baseQuery
        item[kSecAttrAccount] = credentials.accessKeyID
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

    public func delete() throws {
        let status = SecItemDelete(baseQuery as CFDictionary)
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

    private let file: LockedFile<Stored?>

    public init(url: URL) {
        file = LockedFile(url: url, empty: nil, mode: 0o600)
    }

    public func load() throws -> S3Credentials? {
        try file.load().map {
            S3Credentials(accessKeyID: $0.accessKeyID, secretAccessKey: $0.secretAccessKey)
        }
    }

    public func accessKeyID() throws -> String? { try load()?.accessKeyID }

    public func save(_ credentials: S3Credentials) throws {
        try file.change {
            $0 = Stored(
                accessKeyID: credentials.accessKeyID, secretAccessKey: credentials.secretAccessKey)
        }
    }

    public func delete() throws { try file.change { $0 = nil } }
}

/// Credentials in memory, for tests.
public final class InMemoryCredentialStore: CredentialStore {
    private let stored: Mutex<S3Credentials?>

    public init(_ credentials: S3Credentials? = nil) {
        stored = Mutex(credentials)
    }

    public func load() -> S3Credentials? { stored.withLock { $0 } }
    public func accessKeyID() -> String? { stored.withLock { $0?.accessKeyID } }
    public func save(_ credentials: S3Credentials) { stored.withLock { $0 = credentials } }
    public func delete() { stored.withLock { $0 = nil } }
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
