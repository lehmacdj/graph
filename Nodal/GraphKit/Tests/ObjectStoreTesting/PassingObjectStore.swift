import GraphSync

/// A store of the tests that passes each request on, unless it says otherwise.
package protocol PassingObjectStore: ObjectStore {
    /// Throws if it lets nobody in now.
    var base: any ObjectStore { get throws }
}

extension PassingObjectStore {
    package func create() async throws { try await base.create() }
    package func put(
        _ key: String, _ content: ObjectContent, if condition: WriteCondition,
        onProgress: @escaping @Sendable (Int64) -> Void
    ) async throws -> WriteResult {
        try await base.put(key, content, if: condition, onProgress: onProgress)
    }
    package func get(
        _ key: String, unless known: ETag?, limit: Int64?
    ) async throws -> ReadResult {
        try await base.get(key, unless: known, limit: limit)
    }
    package func get(
        _ key: String, range: Range<Int64>, of etag: ETag
    ) async throws -> RangeResult {
        try await base.get(key, range: range, of: etag)
    }
    package func head(_ key: String) async throws -> ObjectInfo? { try await base.head(key) }
    package func delete(_ key: String) async throws { try await base.delete(key) }
    package func list(
        prefix: String, delimiter: String?, startAfter: String?, continuationToken: String?,
        maxKeys: Int?
    ) async throws -> ListPage {
        try await base.list(
            prefix: prefix, delimiter: delimiter, startAfter: startAfter,
            continuationToken: continuationToken, maxKeys: maxKeys)
    }
}
