import Foundation

/// An in-memory `ObjectStore` with S3 listing semantics, for tests. It can
/// inject failures and counts requests.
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

    private var objects: [String: Data] = [:]
    private var faults: [Fault] = []
    public private(set) var requestCounts: [Request: Int] = [:]
    /// Keys in the order they were first written.
    public private(set) var writeLog: [String] = []
    public let pageSize: Int

    public init(pageSize: Int = 1000) {
        self.pageSize = pageSize
    }

    public func inject(_ fault: Fault) { faults.append(fault) }

    /// What `clockOffset()` reports, as if from responses' `Date` headers.
    public var simulatedClockOffset: Int64?

    public func setSimulatedClockOffset(_ offset: Int64?) { simulatedClockOffset = offset }

    public func clockOffset() -> Int64? { simulatedClockOffset }

    public func clearFaults() { faults = [] }

    public var keys: [String] { objects.keys.sorted() }

    public func object(_ key: String) -> Data? { objects[key] }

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

    public func put(_ key: String, data: Data) throws {
        try perform(.put, key) {
            if objects[key] == nil { writeLog.append(key) }
            objects[key] = data
        }
    }

    public func get(_ key: String) throws -> Data {
        try perform(.get, key) {
            guard let data = objects[key] else { throw ObjectStoreError.notFound(key: key) }
            return data
        }
    }

    public func head(_ key: String) throws -> ObjectInfo? {
        try perform(.head, key) {
            objects[key].map { ObjectInfo(key: key, size: Int64($0.count)) }
        }
    }

    public func delete(_ key: String) throws {
        try perform(.delete, key) { objects[key] = nil }
    }

    public func list(
        prefix: String, delimiter: String?, startAfter: String?,
        continuationToken: String?, maxKeys: Int?
    ) throws -> ListPage {
        try perform(.list, prefix) {
            // The continuation token is the last key or prefix returned.
            let after = continuationToken ?? startAfter ?? ""
            let limit = min(maxKeys ?? pageSize, pageSize)
            var page = ListPage(objects: [], commonPrefixes: [], nextContinuationToken: nil)
            var lastPrefix: String?
            var lastReturned: String?
            for key in objects.keys.sorted() where key.hasPrefix(prefix) && key > after {
                let rest = key.dropFirst(prefix.count)
                var common: String?
                if let delimiter, let range = rest.range(of: delimiter) {
                    let p = prefix + rest[..<range.upperBound]
                    if p == lastPrefix || p <= after { continue }
                    common = p
                }
                if page.objects.count + page.commonPrefixes.count == limit {
                    page.nextContinuationToken = lastReturned
                    break
                }
                if let common {
                    lastPrefix = common
                    lastReturned = common
                    page.commonPrefixes.append(common)
                } else {
                    lastReturned = key
                    page.objects.append(ObjectInfo(key: key, size: Int64(objects[key]!.count)))
                }
            }
            return page
        }
    }
}
