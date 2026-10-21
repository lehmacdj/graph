import Foundation
import GraphSync
import Security
import Synchronization

/// Where the service keeps its object-storage credentials. One set serves
/// every configured graph (one user, one account).
public protocol CredentialStore: Sendable {
    /// nil if none are stored.
    func load() throws -> S3Credentials?
    func save(_ credentials: S3Credentials) throws
    /// Removes stored credentials; not an error if there are none.
    func delete() throws
}

/// Credentials as a generic password in the Keychain: the service
/// `io.github.lehmacdj.graph-syncd`, the access key id as the account and
/// the secret as the password.
///
/// Without an access group the item is in the login keychain, which a
/// command-line tool can use without entitlements. With an access group
/// (`<team id>.io.github.lehmacdj.graph-syncd`, say) the item is in the data
/// protection keychain under that group, shared with every program signed by
/// the team with the group in its `keychain-access-groups` entitlement: the
/// app and the agent embedded in it.
public struct KeychainCredentialStore: CredentialStore {
    public static let defaultService = "io.github.lehmacdj.graph-syncd"

    public var service: String
    public var accessGroup: String?
    /// The item's `kSecAttrAccessible` when it is saved (for example
    /// `kSecAttrAccessibleAfterFirstUnlockThisDeviceOnly` for the iOS app,
    /// whose engine may run in the background while the device is locked).
    /// nil: `kSecAttrAccessibleAfterFirstUnlock` with an access group, the
    /// system default without one.
    public var accessible: String?

    public init(
        service: String = defaultService, accessGroup: String? = nil, accessible: String? = nil
    ) {
        self.service = service
        self.accessGroup = accessGroup
        self.accessible = accessible
    }

    private var baseQuery: [CFString: Any] {
        var query: [CFString: Any] = [
            kSecClass: kSecClassGenericPassword,
            kSecAttrService: service,
        ]
        if let accessGroup {
            query[kSecAttrAccessGroup] = accessGroup
            query[kSecUseDataProtectionKeychain] = true
        }
        return query
    }

    public func load() throws -> S3Credentials? {
        var query = baseQuery
        query[kSecReturnAttributes] = true
        query[kSecReturnData] = true
        query[kSecMatchLimit] = kSecMatchLimitOne
        var result: CFTypeRef?
        let status = SecItemCopyMatching(query as CFDictionary, &result)
        if status == errSecItemNotFound { return nil }
        guard status == errSecSuccess else {
            throw ServiceError.keychain(operation: "read the credentials", status: status)
        }
        guard let item = result as? [CFString: Any],
            let account = item[kSecAttrAccount] as? String,
            let data = item[kSecValueData] as? Data,
            let secret = String(data: data, encoding: .utf8)
        else {
            throw ServiceError.keychain(
                operation: "read the credentials", status: errSecInvalidItemRef)
        }
        return S3Credentials(accessKeyID: account, secretAccessKey: secret)
    }

    public func save(_ credentials: S3Credentials) throws {
        try delete()
        var item = baseQuery
        item[kSecAttrAccount] = credentials.accessKeyID
        item[kSecValueData] = Data(credentials.secretAccessKey.utf8)
        item[kSecAttrLabel] = "graph-syncd object storage"
        if let accessible {
            item[kSecAttrAccessible] = accessible
        } else if accessGroup != nil {
            // The agent runs in the background after login.
            item[kSecAttrAccessible] = kSecAttrAccessibleAfterFirstUnlock
        }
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

/// Credentials in memory, for tests.
public final class InMemoryCredentialStore: CredentialStore {
    private let stored: Mutex<S3Credentials?>

    public init(_ credentials: S3Credentials? = nil) {
        stored = Mutex(credentials)
    }

    public func load() -> S3Credentials? { stored.withLock { $0 } }
    public func save(_ credentials: S3Credentials) { stored.withLock { $0 = credentials } }
    public func delete() { stored.withLock { $0 = nil } }
}
