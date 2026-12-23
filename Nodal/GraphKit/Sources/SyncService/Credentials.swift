import Foundation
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
/// (docs/storage-sync.md at 809106c0, Credentials): the service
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

/// Credentials in a JSON file, for tests and scripts that must not touch the
/// Keychain (`--credentials-file <file>`); the file is made readable by its
/// owner only.
public struct FileCredentialStore: CredentialStore {
    public var url: URL

    public init(url: URL) {
        self.url = url
    }

    private struct Stored: Codable {
        var accessKeyID: String
        var secretAccessKey: String
    }

    public func load() throws -> S3Credentials? {
        let data: Data
        do {
            data = try Data(contentsOf: url)
        } catch let error as CocoaError where error.code == .fileReadNoSuchFile {
            return nil
        } catch {
            throw ServiceError.configuration(path: url.path, reason: describe(error))
        }
        do {
            let stored = try JSONDecoder().decode(Stored.self, from: data)
            return S3Credentials(accessKeyID: stored.accessKeyID, secretAccessKey: stored.secretAccessKey)
        } catch {
            throw ServiceError.configuration(path: url.path, reason: describe(error))
        }
    }

    public func accessKeyID() throws -> String? { try load()?.accessKeyID }

    public func save(_ credentials: S3Credentials) throws {
        do {
            try FileManager.default.createDirectory(
                at: url.deletingLastPathComponent(), withIntermediateDirectories: true)
            let data = try JSONEncoder().encode(Stored(
                accessKeyID: credentials.accessKeyID,
                secretAccessKey: credentials.secretAccessKey))
            try data.write(to: url, options: .atomic)
            try FileManager.default.setAttributes(
                [.posixPermissions: 0o600], ofItemAtPath: url.path)
        } catch {
            throw ServiceError.configuration(path: url.path, reason: describe(error))
        }
    }

    public func delete() throws {
        do {
            try FileManager.default.removeItem(at: url)
        } catch let error as CocoaError where error.code == .fileNoSuchFile {
        } catch {
            throw ServiceError.configuration(path: url.path, reason: describe(error))
        }
    }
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
