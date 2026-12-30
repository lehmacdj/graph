import Foundation
import GraphEncryption
import GraphLogStore
import GraphStore
@testable import GraphSync
@testable import SyncService
import Synchronization
import Testing

/// A bucket that lets in only who has the credentials that are valid now, like a provider.
private final class GuardedBucket: Sendable {
    let objects = InMemoryObjectStore()
    let valid: Mutex<S3Credentials?>
    let refusals = Mutex(0)
    static let refusal = ObjectStoreError.http(
        status: 403, code: "InvalidAccessKeyId", message: nil, request: "GET b")

    init(_ valid: S3Credentials?) { self.valid = Mutex(valid) }

    func open(_ remote: RemoteOptions, _ credentials: () throws -> S3Credentials) throws
        -> any ObjectStore { Door(bucket: self, credentials: try credentials()) }

    private struct Door: ObjectStore {
        let bucket: GuardedBucket
        let credentials: S3Credentials

        private func enter() throws -> InMemoryObjectStore {
            if bucket.valid.withLock({ $0 }) == credentials { return bucket.objects }
            bucket.refusals.withLock { $0 += 1 }
            throw GuardedBucket.refusal
        }

        func put(
            _ key: String, _ content: ObjectContent, if condition: WriteCondition,
            onProgress: @escaping @Sendable () -> Void
        ) async throws -> WriteResult {
            try await enter().put(key, content, if: condition, onProgress: onProgress)
        }
        func get(_ key: String, unless known: ETag?, limit: Int64?) async throws -> ReadResult {
            try await enter().get(key, unless: known, limit: limit)
        }
        func get(_ key: String, range: Range<Int64>, of etag: ETag) async throws -> RangeResult {
            try await enter().get(key, range: range, of: etag)
        }
        func head(_ key: String) async throws -> ObjectInfo? { try await enter().head(key) }
        func delete(_ key: String) async throws { try await enter().delete(key) }
        func list(
            prefix: String, delimiter: String?, startAfter: String?,
            continuationToken: String?, maxKeys: Int?
        ) async throws -> ListPage {
            try await enter().list(
                prefix: prefix, delimiter: delimiter, startAfter: startAfter,
                continuationToken: continuationToken, maxKeys: maxKeys)
        }
    }
}

/// One credential for each bucket, which iCloud Keychain brings to every device of an Apple Account
/// (docs/storage-sync-next/commands-and-configuration.md, Credentials). Here a fake Keychain gets
/// the items, as nothing else tells the programs.
@Suite struct SharedCredentialTests {
    private let one = S3Credentials(accessKeyID: "ONE", secretAccessKey: "first-secret")
    private let two = S3Credentials(accessKeyID: "TWO", secretAccessKey: "second-secret")
    private let id = BucketID(endpoint: "https://e.example", bucket: "b")

    private func words(prefix: String) -> [String] {
        ["--endpoint", id.endpoint, "--bucket", id.bucket, "--prefix", prefix]
    }

    /// What iCloud Keychain does.
    private func deliver(_ credentials: S3Credentials, to keychain: FakeKeychain) {
        keychain.state.withLock {
            $0.items[.init(id)] = .init(
                data: Data(credentials.secretAccessKey.utf8),
                generic: Data(credentials.accessKeyID.utf8))
        }
    }

    /// A Mac with a Keychain of its own, or with one that another Mac shares with it.
    private func mac(
        _ bucket: GuardedBucket, _ keychain: FakeKeychain, like other: Mac? = nil,
        adjust: @escaping @Sendable (inout ServiceContext) -> Void = { _ in }
    ) -> Mac {
        Mac(bucketOf: other) {
            $0.credentials = KeychainCredentialStore(keychain: keychain)
            $0.bucket = { try bucket.open($0, $1) }
            adjust(&$0)
        }
    }

    // MARK: Entering

    /// The bucket checks what is stored, and some buckets refuse requests that name another region.
    @Test func triesCredentialsWithTheRegion() async throws {
        let regions = Mutex<[String]>([]), bucket = InMemoryObjectStore()
        let mac = Mac {
            $0.bucket = { remote, _ in
                regions.withLock { $0.append(remote.region) }
                return bucket
            }
        }
        func store(_ endpoint: String, _ words: [String] = []) async throws {
            let command = ["set-credentials", "--access-key-id", "ONE", "--endpoint", endpoint]
            #expect(try await mac.run(command + ["--bucket", "b"] + words, answers: ["s"]).status == 0)
        }
        try await store("https://S3.eu-west-1.amazonaws.com")
        try await store("https://s3.eu-west-1.amazonaws.com", ["--region", "given"])
        try await store(id.endpoint)
        try mac.configuration.change {
            $0.set(GraphConfiguration(
                directory: mac.path("g"),
                ConfiguredGraph(testGraph, remote: RemoteOptions(
                    endpoint: id.endpoint, bucket: id.bucket, prefix: "p", region: "configured"))))
        }
        try await store(id.endpoint)
        #expect(regions.withLock { $0 } == ["eu-west-1", "given", "auto", "configured"])
    }

    /// A mistyped one would reach every device.
    @Test func commandStoresOnlyAcceptedCredentials() async throws {
        let bucket = GuardedBucket(one), keychain = FakeKeychain(), mac = mac(bucket, keychain)
        let command = ["set-credentials", "--access-key-id"], place = Array(words(prefix: "").prefix(4))
        for _ in 1...2 {
            let refused = try await mac.run(command + ["TWO"] + place, answers: ["second-secret"])
            #expect(refused.status == 1 && refused.text.contains("(credentials-not-accepted)"))
            #expect(!refused.text.contains("secret"))
            #expect(try KeychainCredentialStore(keychain: keychain).load(for: id)
                == (keychain.state.withLock { $0.items.isEmpty } ? nil : one))
            let stored = try await mac.run(command + ["ONE"] + place, answers: ["first-secret"])
            #expect(stored.status == 0, "\(stored.text)")
            #expect(try KeychainCredentialStore(keychain: keychain).load(for: id) == one)
        }
    }
}
