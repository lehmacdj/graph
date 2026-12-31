import GraphSync
import Synchronization

/// The bucket of an engine. When it refuses a request, and before each one after that until it
/// accepts one, this looks whether other credentials are stored now, and if so, goes on with those.
/// Nothing announces what iCloud Keychain delivers
/// (docs/storage-sync-next/commands-and-configuration.md, Credentials).
final class EngineBucket: ObjectStore {
    private struct Access {
        var credentials: S3Credentials
        var bucket: any ObjectStore
        /// Whether that was the bucket's latest answer to them.
        var isRefused = false
    }

    private let access: Mutex<Access>
    private let stored: @Sendable () throws -> S3Credentials?
    private let open: @Sendable (S3Credentials) throws -> any ObjectStore

    /// - Parameter bucket: opened with `credentials`.
    init(
        _ bucket: any ObjectStore, _ credentials: S3Credentials,
        stored: @escaping @Sendable () throws -> S3Credentials?,
        open: @escaping @Sendable (S3Credentials) throws -> any ObjectStore
    ) {
        access = Mutex(Access(credentials: credentials, bucket: bucket))
        self.stored = stored
        self.open = open
    }

    /// - Parameter again: called before the body runs a second time.
    private func request<T: Sendable>(
        again: () -> Void = {}, _ body: (any ObjectStore) async throws -> T
    ) async throws -> T {
        var used = access.withLock { $0 }
        if used.isRefused, let other = access(insteadOf: used) { used = other }
        do {
            return try await attempt(body, with: used)
        } catch let refusal as ObjectStoreError where refusal.mayBeForTheCredentials {
            guard let other = access(insteadOf: used) else { throw refusal }
            again()
            return try await attempt(body, with: other)
        }
    }

    private func attempt<T: Sendable>(
        _ body: (any ObjectStore) async throws -> T, with used: Access
    ) async throws -> T {
        func note(isRefused: Bool) {
            access.withLock {
                if $0.credentials == used.credentials { $0.isRefused = isRefused }
            }
        }
        do {
            let result = try await body(used.bucket)
            note(isRefused: false)
            return result
        } catch let refusal as ObjectStoreError where refusal.mayBeForTheCredentials {
            note(isRefused: true)
            throw refusal
        }
    }

    /// Nil if no others are stored, or if they can't be read: what the bucket said is still why the
    /// request failed.
    private func access(insteadOf refused: Access) -> Access? {
        access.withLock { access in
            // Otherwise another request has found them.
            if access.credentials == refused.credentials {
                guard let other = try? stored(), other != refused.credentials,
                    let bucket = try? open(other)
                else { return nil }
                access = Access(credentials: other, bucket: bucket)
            }
            return access
        }
    }

    func put(
        _ key: String, _ content: ObjectContent, if condition: WriteCondition,
        onProgress: @escaping @Sendable (Int64) -> Void
    ) async throws -> WriteResult {
        try await request(again: { onProgress(0) }) {
            try await $0.put(key, content, if: condition, onProgress: onProgress)
        }
    }

    func get(_ key: String, unless known: ETag?, limit: Int64?) async throws -> ReadResult {
        try await request { try await $0.get(key, unless: known, limit: limit) }
    }

    func get(_ key: String, range: Range<Int64>, of etag: ETag) async throws -> RangeResult {
        try await request { try await $0.get(key, range: range, of: etag) }
    }

    func head(_ key: String) async throws -> ObjectInfo? {
        try await request { try await $0.head(key) }
    }

    func delete(_ key: String) async throws { try await request { try await $0.delete(key) } }

    func list(
        prefix: String, delimiter: String?, startAfter: String?,
        continuationToken: String?, maxKeys: Int?
    ) async throws -> ListPage {
        try await request {
            try await $0.list(
                prefix: prefix, delimiter: delimiter, startAfter: startAfter,
                continuationToken: continuationToken, maxKeys: maxKeys)
        }
    }

    func clockOffset() async -> Int64? { await access.withLock { $0 }.bucket.clockOffset() }
}
