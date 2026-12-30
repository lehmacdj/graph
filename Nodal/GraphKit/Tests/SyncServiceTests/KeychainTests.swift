import Foundation
@testable import GraphEncryption
import GraphStore
import GraphSync
import Security
import Synchronization
import Testing

@testable import SyncService

/// Generic passwords in memory, as the data protection keychain keeps them. It refuses calls
/// that would reach another keychain or another group.
final class FakeKeychain: Keychain {
    struct Name: Hashable { var service: String, account: String, isSynchronizable: Bool }
    struct Item: Equatable {
        var data: Data?, generic: Data?, accessible: String?, label: String?
        mutating func set(_ attributes: [CFString: Any]) {
            if let new = attributes[kSecValueData] { data = new as? Data }
            if let new = attributes[kSecAttrGeneric] { generic = new as? Data }
            if let new = attributes[kSecAttrAccessible] { accessible = new as? String }
            if let new = attributes[kSecAttrLabel] { label = new as? String }
        }
    }
    struct State {
        var items: [Name: Item] = [:]
        /// The accounts whose secrets were read.
        var secretsRead: [String] = []
        var failure: OSStatus?
        /// Runs once before the next item is added, as another program.
        var beforeAdd: (@Sendable (inout [Name: Item]) -> Void)?
    }
    let state: Mutex<State>

    init(failure: OSStatus? = nil) { state = Mutex(State(failure: failure)) }

    private func matches(_ query: [CFString: Any], _ name: Name) -> Bool {
        name.service == query[kSecAttrService] as? String
            && name.isSynchronizable == query[kSecAttrSynchronizable] as? Bool
            && (query[kSecAttrAccount] == nil || name.account == query[kSecAttrAccount] as? String)
    }

    private func call(
        _ query: [CFString: Any], setting attributes: [CFString: Any] = [:],
        _ body: (inout State) -> OSStatus
    ) -> OSStatus {
        // SecItem.h: "Items stored or obtained using the kSecAttrSynchronizable key may not also
        // specify a kSecAttrAccessible value which is incompatible with syncing".
        let ofThisDevice = [
            kSecAttrAccessibleWhenPasscodeSetThisDeviceOnly, kSecAttrAccessibleWhenUnlockedThisDeviceOnly,
            kSecAttrAccessibleAfterFirstUnlockThisDeviceOnly,
        ] as [String]
        if query[kSecAttrSynchronizable] as? Bool == true,
            let accessible = attributes[kSecAttrAccessible] as? String,
            ofThisDevice.contains(accessible) { return errSecParam }
        guard query[kSecClass] as? String == kSecClassGenericPassword as String,
            query[kSecUseDataProtectionKeychain] as? Bool == true,
            query[kSecAttrAccessGroup] as? String == "YJTZ9H869C.io.github.lehmacdj.graph",
            query[kSecAttrSynchronizable] is Bool, query[kSecAttrService] is String
        else { return errSecParam }
        return state.withLock { state in state.failure ?? body(&state) }
    }

    func copyMatching(_ query: [CFString: Any]) -> (status: OSStatus, result: Any?) {
        var result: Any?
        let withData = query[kSecReturnData] as? Bool == true
        let isAll = query[kSecMatchLimit] as? String == kSecMatchLimitAll as String
        let status = call(query) { state in
            let found = state.items.filter { matches(query, $0.key) }
            if found.isEmpty { return errSecItemNotFound }
            let results = found.map { name, item in
                var result: [CFString: Any] = [kSecAttrAccount: name.account]
                result[kSecAttrGeneric] = item.generic
                if withData {
                    result[kSecValueData] = item.data
                    state.secretsRead.append(name.account)
                }
                return result
            }
            result = isAll ? results : results[0]
            return errSecSuccess
        }
        return (status, result)
    }

    func add(_ item: [CFString: Any]) -> OSStatus {
        call(item, setting: item) { state in
            guard let account = item[kSecAttrAccount] as? String else { return errSecParam }
            state.beforeAdd?(&state.items)
            state.beforeAdd = nil
            let name = Name(
                service: item[kSecAttrService] as! String, account: account,
                isSynchronizable: item[kSecAttrSynchronizable] as! Bool)
            if state.items[name] != nil { return errSecDuplicateItem }
            state.items[name] = Item()
            state.items[name]?.set(item)
            return errSecSuccess
        }
    }

    func update(_ query: [CFString: Any], to attributes: [CFString: Any]) -> OSStatus {
        call(query, setting: attributes) { state in
            let names = state.items.keys.filter { matches(query, $0) }
            for name in names { state.items[name]?.set(attributes) }
            return names.isEmpty ? errSecItemNotFound : errSecSuccess
        }
    }
}

extension FakeKeychain.Name {
    /// Of a bucket's credentials.
    init(_ bucket: BucketID, isSynchronizable: Bool = true) {
        self.init(
            service: "io.github.lehmacdj.graph-syncd", account: "\(bucket.endpoint) \(bucket.bucket)",
            isSynchronizable: isSynchronizable)
    }
}

/// The Keychain's items with a fake one. No test touches the real one, so whether macOS
/// accepts these calls is checked by hand.
@Suite struct KeychainTests {
    let keychain = FakeKeychain()
    let bucket = BucketID(endpoint: "https://e.example", bucket: "graphs")
    var credentials: KeychainCredentialStore { KeychainCredentialStore(keychain: keychain) }
    var keys: KeychainGraphKeyStore { KeychainGraphKeyStore(keychain: keychain) }

    /// The item is the one of commands-and-configuration.md, Credentials.
    @Test func credentialsItem() throws {
        #expect(try credentials.load(for: bucket) == nil)
        #expect(try credentials.accessKeyID(for: bucket) == nil)
        #expect(try credentials.buckets().isEmpty)
        try credentials.save(S3Credentials(accessKeyID: "AK", secretAccessKey: "s1"), for: bucket)
        let name = FakeKeychain.Name(
            service: "io.github.lehmacdj.graph-syncd", account: "https://e.example graphs",
            isSynchronizable: true)
        #expect(keychain.state.withLock { $0.items } == [name: .init(
            data: Data("s1".utf8), generic: Data("AK".utf8),
            accessible: kSecAttrAccessibleAfterFirstUnlock as String,
            label: "graph-syncd object storage")])

        #expect(try credentials.accessKeyID(for: bucket) == "AK")
        #expect(try credentials.buckets() == [bucket])
        #expect(keychain.state.withLock { $0.secretsRead }.isEmpty)
        #expect(try credentials.load(for: bucket)
            == S3Credentials(accessKeyID: "AK", secretAccessKey: "s1"))
    }

    /// New credentials replace those of the same bucket only, also if another program stores
    /// some meanwhile.
    @Test func credentialsAreReplaced() throws {
        let other = BucketID(endpoint: "https://e.example", bucket: "other")
        let new = S3Credentials(accessKeyID: "BK", secretAccessKey: "s2")
        try credentials.save(S3Credentials(accessKeyID: "AK", secretAccessKey: "s1"), for: bucket)
        try credentials.save(S3Credentials(accessKeyID: "OK", secretAccessKey: "s3"), for: other)
        try credentials.save(new, for: bucket)
        #expect(try credentials.load(for: bucket) == new)
        #expect(try credentials.accessKeyID(for: other) == "OK")

        let late = BucketID(endpoint: "https://e.example", bucket: "late")
        keychain.state.withLock {
            $0.beforeAdd = { $0[.init(late)] = .init(data: Data("x".utf8)) }
        }
        try credentials.save(new, for: late)
        #expect(try credentials.load(for: late) == new)
        #expect(Set(try credentials.buckets()) == [bucket, other, late])
    }

    /// An item that stays on this device, as test versions stored it, is another one.
    @Test func itemOfThisDeviceDoesNotCount() throws {
        let old = FakeKeychain.Name(bucket, isSynchronizable: false)
        let item = FakeKeychain.Item(
            data: Data("old".utf8), generic: Data("OLD".utf8),
            accessible: kSecAttrAccessibleAfterFirstUnlockThisDeviceOnly as String)
        keychain.state.withLock { $0.items[old] = item }
        #expect(try credentials.load(for: bucket) == nil)
        #expect(try credentials.accessKeyID(for: bucket) == nil)
        #expect(try credentials.buckets().isEmpty)
        let new = S3Credentials(accessKeyID: "AK", secretAccessKey: "s1")
        for _ in 1...2 {
            try credentials.save(new, for: bucket)
            #expect(try credentials.load(for: bucket) == new)
            #expect(try credentials.buckets() == [bucket])
        }
        #expect(keychain.state.withLock { $0.items[old] } == item)
    }

    /// The item is the one of encryption.md, Keys on devices.
    @Test func keyItem() throws {
        let graph = GraphID.random()
        #expect(try keys.items(of: graph).isEmpty)
        let key = GraphKeys(graph: graph, key: try .random())
        try keys.add(key)
        let name = FakeKeychain.Name(
            service: "io.github.lehmacdj.graph.key", account: "\(graph.hex).\(key.id.hex)",
            isSynchronizable: true)
        let item = FakeKeychain.Item(
            data: key.key.bytes, accessible: kSecAttrAccessibleAfterFirstUnlock as String,
            label: "graph key")
        #expect(keychain.state.withLock { $0.items } == [name: item])
        // Another program has made the same key.
        try keys.add(key)
        #expect(keychain.state.withLock { $0.items } == [name: item])
    }

    /// iCloud Keychain would delete the key on every device, so no call deletes anything.
    @Test func credentialsLeaveTheKey() throws {
        let key = GraphKeys(graph: .random(), key: try .random())
        try keys.add(key)
        let before = keychain.state.withLock { $0.items }
        for secret in ["s1", "s2"] {
            try credentials.save(S3Credentials(accessKeyID: "AK", secretAccessKey: secret), for: bucket)
        }
        var after = keychain.state.withLock { $0.items }
        after[.init(bucket)] = nil
        #expect(after == before)
        #expect(try keys.items(of: key.graph) == [key.id: key.key.bytes])
    }

    /// A graph's keys are read without those of other graphs, and names that aren't a key's
    /// are left out.
    @Test func keysOfOneGraph() throws {
        let graph = GraphID.random(), other = GraphID.random()
        let mine = [
            GraphKeys(graph: graph, key: try .random()), GraphKeys(graph: graph, key: try .random()),
        ]
        for key in mine { try keys.add(key) }
        try keys.add(GraphKeys(graph: other, key: try .random()))
        keychain.state.withLock {
            $0.items[.init(
                service: "io.github.lehmacdj.graph.key", account: "\(graph.hex).junk",
                isSynchronizable: true)] = .init(data: Data(count: 32))
        }
        #expect(try keys.items(of: graph)
            == Dictionary(uniqueKeysWithValues: mine.map { ($0.id, $0.key.bytes) }))
        #expect(Set(keychain.state.withLock { $0.secretsRead })
            == Set(mine.map { "\(graph.hex).\($0.id.hex)" }))
    }

    /// A damaged item is given as it is, for the check of whoever takes the key, and isn't
    /// replaced: that would happen on every device.
    @Test func damagedKeyItem() throws {
        let key = GraphKeys(graph: .random(), key: try .random())
        try keys.add(key)
        for data in [Data(count: 32), Data([1]), nil] {
            keychain.state.withLock { for name in $0.items.keys { $0.items[name]?.data = data } }
            #expect(try keys.items(of: key.graph) == [key.id: data ?? Data()])
            #expect(throws: InvalidKeyItem(graph: key.graph, id: key.id)) { try keys.add(key) }
            #expect(keychain.state.withLock { $0.items.values.map(\.data) } == [data])
        }
    }

    /// Every call says why it failed, and none takes a failure for "nothing is stored".
    @Test(arguments: [
        (errSecMissingEntitlement, "keychain-group-missing"),
        (errSecInteractionNotAllowed, "keychain-not-available"),
        (errSecNotAvailable, "keychain-not-available"), (errSecAuthFailed, "keychain-error"),
    ]) func failures(status: OSStatus, code: String) throws {
        keychain.state.withLock { $0.failure = status }
        let key = GraphKeys(graph: .random(), key: try .random())
        let calls: [() throws -> Void] = [
            { _ = try credentials.load(for: bucket) },
            { _ = try credentials.accessKeyID(for: bucket) },
            { try credentials.save(.init(accessKeyID: "A", secretAccessKey: "s"), for: bucket) },
            { _ = try credentials.buckets() },
            { _ = try keys.items(of: key.graph) },
            { try keys.add(key) },
        ]
        for call in calls {
            let error = #expect(throws: ServiceError.self) { try call() }
            #expect(error?.description.contains("(\(code), OSStatus \(status))") == true)
        }
    }
}
