import Foundation
import GraphEncryption
import GraphStore
import GraphSync
import Security

/// The calls of the data protection keychain, so that tests need no real one.
protocol Keychain: Sendable {
    func copyMatching(_ query: [CFString: Any]) -> (status: OSStatus, result: Any?)
    func add(_ item: [CFString: Any]) -> OSStatus
    func update(_ query: [CFString: Any], to attributes: [CFString: Any]) -> OSStatus
}

private struct SystemKeychain: Keychain {
    func copyMatching(_ query: [CFString: Any]) -> (status: OSStatus, result: Any?) {
        var result: CFTypeRef?
        let status = SecItemCopyMatching(query as CFDictionary, &result)
        return (status, result)
    }

    func add(_ item: [CFString: Any]) -> OSStatus { SecItemAdd(item as CFDictionary, nil) }

    func update(_ query: [CFString: Any], to attributes: [CFString: Any]) -> OSStatus {
        SecItemUpdate(query as CFDictionary, attributes as CFDictionary)
    }
}

/// The generic passwords of one service, in the access group that Nodal (iOS and Mac
/// Catalyst) and `graph-syncd.app` share through their `keychain-access-groups` entitlement.
/// A program without the group in its entitlements gets `errSecMissingEntitlement`.
///
/// iCloud Keychain carries them to the user's other devices, and changing or deleting one does so
/// on all of them. So nothing here deletes any. While iCloud Keychain is off, they are items of this
/// device only, for which every call works the same.
private struct SharedPasswords {
    /// `$(AppIdentifierPrefix)io.github.lehmacdj.graph`.
    static let accessGroup = "YJTZ9H869C.io.github.lehmacdj.graph"

    let keychain: any Keychain
    let service: String

    func query(_ account: String? = nil) -> [CFString: Any] {
        var query: [CFString: Any] = [
            kSecClass: kSecClassGenericPassword,
            kSecAttrService: service,
            kSecAttrAccessGroup: Self.accessGroup,
            // Part of an item's identity. Without it, a query finds only items that stay on this
            // device, and with it only the others.
            kSecAttrSynchronizable: true,
            // Ignored on iOS and Mac Catalyst. graph-syncd.app needs it to leave the
            // file-based login keychain alone.
            kSecUseDataProtectionKeychain: true,
        ]
        query[kSecAttrAccount] = account
        return query
    }

    /// The attributes of an item, with its data if that is asked for; nil if there is none.
    func item(
        _ account: String, withData: Bool, for operation: String
    ) throws -> [CFString: Any]? {
        let asked: [CFString: Any] = [
            kSecReturnAttributes: true, kSecReturnData: withData, kSecMatchLimit: kSecMatchLimitOne,
        ]
        let found = keychain.copyMatching(query(account).merging(asked) { $1 })
        if found.status == errSecItemNotFound { return nil }
        try check(found.status, operation)
        guard let item = found.result as? [CFString: Any] else {
            throw ServiceError.keychain(operation: operation, status: errSecInvalidItemRef)
        }
        return item
    }

    /// The accounts of all items. This reads no secret.
    func accounts(for operation: String) throws -> [String] {
        let asked: [CFString: Any] = [
            kSecReturnAttributes: true, kSecMatchLimit: kSecMatchLimitAll,
        ]
        let found = keychain.copyMatching(query().merging(asked) { $1 })
        if found.status == errSecItemNotFound { return [] }
        try check(found.status, operation)
        guard let items = found.result as? [[CFString: Any]] else {
            throw ServiceError.keychain(operation: operation, status: errSecInvalidItemRef)
        }
        return items.compactMap { $0[kSecAttrAccount] as? String }
    }

    func check(_ status: OSStatus, _ operation: String) throws {
        guard status == errSecSuccess else {
            throw ServiceError.keychain(operation: operation, status: status)
        }
    }
}

/// The credentials of each bucket as one item, for all of the user's devices
/// (docs/storage-sync-next/commands-and-configuration.md, Credentials).
public struct KeychainCredentialStore: CredentialStore {
    private let passwords: SharedPasswords

    public init() { self.init(keychain: SystemKeychain()) }

    init(keychain: any Keychain) {
        passwords = SharedPasswords(
            keychain: keychain, service: "io.github.lehmacdj.graph-syncd")
    }

    public func buckets() throws -> [BucketID] {
        try passwords.accounts(for: "look which credentials are stored")
            .compactMap(BucketID.init(account:))
    }

    public func load(for bucket: BucketID) throws -> S3Credentials? {
        let operation = "read the credentials"
        guard let item = try passwords.item(bucket.account, withData: true, for: operation)
        else { return nil }
        guard let id = Self.accessKeyID(item),
            let data = item[kSecValueData] as? Data,
            let secret = String(data: data, encoding: .utf8)
        else { throw ServiceError.keychain(operation: operation, status: errSecDecode) }
        return S3Credentials(accessKeyID: id, secretAccessKey: secret)
    }

    public func accessKeyID(for bucket: BucketID) throws -> String? {
        try passwords.item(bucket.account, withData: false, for: "read the access key id")
            .flatMap(Self.accessKeyID)
    }

    private static func accessKeyID(_ item: [CFString: Any]) -> String? {
        (item[kSecAttrGeneric] as? Data).flatMap { String(data: $0, encoding: .utf8) }
    }

    /// If this fails, what was stored before is still there.
    public func save(_ credentials: S3Credentials, for bucket: BucketID) throws {
        let attributes: [CFString: Any] = [
            kSecAttrGeneric: Data(credentials.accessKeyID.utf8),
            kSecValueData: Data(credentials.secretAccessKey.utf8),
            kSecAttrLabel: "graph-syncd object storage",
            // Readable by the launch agent and by background refresh after the first unlock.
            kSecAttrAccessible: kSecAttrAccessibleAfterFirstUnlock,
        ]
        let query = passwords.query(bucket.account), keychain = passwords.keychain
        var status = keychain.update(query, to: attributes)
        if status == errSecItemNotFound {
            status = keychain.add(query.merging(attributes) { $1 })
            // Another program has just added one, or iCloud Keychain has brought it.
            if status == errSecDuplicateItem { status = keychain.update(query, to: attributes) }
        }
        try passwords.check(status, "store the credentials")
    }
}

/// The key of each graph as one item, for all of the user's devices
/// (docs/storage-sync-next/encryption.md, Keys on devices). Nothing here changes one.
public struct KeychainGraphKeyStore: GraphKeyStore {
    private let passwords: SharedPasswords

    public init() { self.init(keychain: SystemKeychain()) }

    init(keychain: any Keychain) {
        passwords = SharedPasswords(keychain: keychain, service: "io.github.lehmacdj.graph.key")
    }

    private static func account(_ graph: GraphID, _ id: KeyID) -> String {
        "\(graph.hex).\(id.hex)"
    }

    /// Reads the secrets of this graph only, not those of all graphs.
    public func items(of graph: GraphID) throws -> [KeyID: Data] {
        let operation = "read the graph's key"
        var items: [KeyID: Data] = [:]
        for account in try passwords.accounts(for: operation)
        where account.hasPrefix("\(graph.hex).") {
            guard let id = KeyID(hex: String(account.dropFirst(graph.hex.count + 1))),
                let item = try passwords.item(account, withData: true, for: operation)
            else { continue }
            // One without data is damaged, which whoever takes the key finds out.
            items[id] = item[kSecValueData] as? Data ?? Data()
        }
        return items
    }

    public func add(_ keys: GraphKeys) throws {
        let operation = "store the graph's key", account = Self.account(keys.graph, keys.id)
        let attributes: [CFString: Any] = [
            kSecValueData: keys.key.bytes,
            kSecAttrLabel: "graph key",
            // Readable by the launch agent and by background refresh after the first unlock.
            kSecAttrAccessible: kSecAttrAccessibleAfterFirstUnlock,
        ]
        let status = passwords.keychain.add(passwords.query(account).merging(attributes) { $1 })
        // The account says what the key is, so another program has stored the same one.
        if status == errSecDuplicateItem {
            let item = try passwords.item(account, withData: true, for: operation)
            _ = try GraphKeys(
                graph: keys.graph, storedKey: item?[kSecValueData] as? Data ?? Data(), id: keys.id)
            return
        }
        try passwords.check(status, operation)
    }
}
