import Foundation

/// An in-memory `ObjectStore` with S3 listing semantics, for tests. It can
/// inject failures and counts requests. Like Azure's, its ETags change at
/// every write, whatever the bytes, so that nothing comes to rely on more.
public actor InMemoryObjectStore: ObjectStore {
    public enum Request: Hashable, Sendable { case put, get, head, delete, list }

    /// A failure to inject into the next matching request. With
    /// `afterApplying`, the request takes effect and then fails (a lost
    /// response).
    public struct Fault: Sendable {
        public var request: Request
        public var keyPrefix: String
        public var error: any Error & Sendable
        public var afterApplying: Bool

        public init(
            _ request: Request, keyPrefix: String = "", afterApplying: Bool = false,
            error: any Error & Sendable = ObjectStoreError.transport(
                code: URLError.networkConnectionLost.rawValue,
                description: "The network connection was lost.", request: "test")
        ) {
            self.request = request
            self.keyPrefix = keyPrefix
            self.error = error
            self.afterApplying = afterApplying
        }
    }

    private var objects: [String: StoredObject] = [:]
    private var writes = 0
    private var faults: [Fault] = []
    private var damagedDownloads: [String: Int] = [:]
    public private(set) var requestCounts: [Request: Int] = [:]
    /// Keys in the order they were first written.
    public private(set) var writeLog: [String] = []
    public let pageSize: Int

    public init(pageSize: Int = 1000) {
        self.pageSize = pageSize
    }

    public func inject(_ fault: Fault) { faults.append(fault) }

    /// Alters the last byte of the next `count` downloads of an object, as
    /// damage from transit does.
    public func damageDownloads(of key: String, count: Int = 1) {
        damagedDownloads[key] = count
    }

    /// What `clockOffset()` reports, as if from responses' `Date` headers.
    public var simulatedClockOffset: Int64?

    public func setSimulatedClockOffset(_ offset: Int64?) { simulatedClockOffset = offset }

    public func clockOffset() -> Int64? { simulatedClockOffset }

    public func clearFaults() { faults = [] }

    public var keys: [String] { objects.keys.sorted() }

    public func object(_ key: String) -> Data? { objects[key]?.data }

    private func takeFault(_ request: Request, _ key: String) -> Fault? {
        guard let i = faults.firstIndex(where: {
            $0.request == request && key.hasPrefix($0.keyPrefix)
        }) else { return nil }
        return faults.remove(at: i)
    }

    private func perform<T>(
        _ request: Request, _ key: String, _ body: () throws -> T
    ) throws -> T {
        requestCounts[request, default: 0] += 1
        let fault = takeFault(request, key)
        if let fault, !fault.afterApplying { throw fault.error }
        let result = try body()
        if let fault { throw fault.error }
        return result
    }

    public func put(
        _ key: String, _ content: ObjectContent, if condition: WriteCondition,
        onProgress: @escaping @Sendable (Int64) -> Void
    ) throws -> WriteResult {
        try perform(.put, key) {
            let current = objects[key]
            switch condition {
            case .none: break
            case .unchanged(let etag): if current?.etag != etag { return .refused }
            case .absent: if current != nil { return .refused }
            }
            let data = switch content {
            case .data(let data): data
            case .file(let url): try Data(contentsOf: url)
            }
            if current == nil { writeLog.append(key) }
            writes += 1
            let etag = ETag(rawValue: "\"\(writes)\"")
            objects[key] = StoredObject(data: data, etag: etag, lastModified: Date())
            return .written(etag)
        }
    }

    public func get(_ key: String, unless known: ETag?, limit: Int64?) throws -> ReadResult {
        try perform(.get, key) {
            guard let object = objects[key] else { return .absent }
            if object.etag == known { return .unchanged }
            if let limit, object.data.count > limit { return .tooLarge(info(key)!) }
            var download = object
            if let left = damagedDownloads[key], left > 0, let last = download.data.popLast() {
                damagedDownloads[key] = left - 1
                download.data.append(last ^ 1)
            }
            return .object(download)
        }
    }

    public func get(_ key: String, range: Range<Int64>, of etag: ETag) throws -> RangeResult {
        try perform(.get, key) {
            guard let object = objects[key] else { return .absent }
            guard object.etag == etag else { return .changed }
            guard !range.isEmpty, range.lowerBound >= 0, range.upperBound <= object.data.count
            else {
                throw ObjectStoreError.http(
                    status: 416, code: "InvalidRange", message: nil, request: "GET \(key)")
            }
            return .bytes(object.data.dropFirst(Int(range.lowerBound)).prefix(range.count))
        }
    }

    private func info(_ key: String) -> ObjectInfo? {
        objects[key].map {
            ObjectInfo(
                key: key, size: Int64($0.data.count), etag: $0.etag,
                lastModified: $0.lastModified)
        }
    }

    public func head(_ key: String) throws -> ObjectInfo? {
        try perform(.head, key) { info(key) }
    }

    public func delete(_ key: String) throws {
        try perform(.delete, key) { objects[key] = nil }
    }

    public func list(
        prefix: String, delimiter: String?, startAfter: String?,
        continuationToken: String?, maxKeys: Int?
    ) throws -> ListPage {
        try perform(.list, prefix) {
            ListPage.page(
                of: objects.keys, prefix: prefix, delimiter: delimiter, startAfter: startAfter,
                continuationToken: continuationToken, limit: min(maxKeys ?? pageSize, pageSize),
                info: info)
        }
    }
}
