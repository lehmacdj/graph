import Foundation

/// An object in a listing or a HEAD response.
public struct ObjectInfo: Sendable, Equatable {
    public var key: String
    public var size: Int64

    public init(key: String, size: Int64) {
        self.key = key
        self.size = size
    }
}

/// One page of a listing (S3 ListObjectsV2 semantics).
public struct ListPage: Sendable, Equatable {
    /// Objects in ascending key order.
    public var objects: [ObjectInfo]
    /// With a delimiter: the distinct key prefixes up to and including the
    /// first delimiter after `prefix`, in ascending order.
    public var commonPrefixes: [String]
    /// Pass back as `continuationToken` to get the next page; nil on the last.
    public var nextContinuationToken: String?

    public init(objects: [ObjectInfo], commonPrefixes: [String], nextContinuationToken: String?) {
        self.objects = objects
        self.commonPrefixes = commonPrefixes
        self.nextContinuationToken = nextContinuationToken
    }
}

/// The operations the sync engine needs from S3-compatible object storage.
public protocol ObjectStore: Sendable {
    func put(_ key: String, data: Data) async throws
    /// Throws `ObjectStoreError.notFound` if there is no such object.
    func get(_ key: String) async throws -> Data
    /// nil if there is no such object.
    func head(_ key: String) async throws -> ObjectInfo?
    func delete(_ key: String) async throws
    func list(
        prefix: String, delimiter: String?, startAfter: String?,
        continuationToken: String?, maxKeys: Int?
    ) async throws -> ListPage
    /// How far this machine's clock is ahead of the service's, in ms, from
    /// the `Date` header of the latest response (local minus remote; nil if
    /// unknown). Only reported, never used to stamp or judge operations.
    func clockOffset() async -> Int64?
}

extension ObjectStore {
    /// No clock to compare with (a local directory, for example).
    public func clockOffset() async -> Int64? { nil }

    /// Every page of a listing, concatenated.
    public func listAll(
        prefix: String, delimiter: String? = nil, startAfter: String? = nil
    ) async throws -> (objects: [ObjectInfo], commonPrefixes: [String]) {
        var objects: [ObjectInfo] = []
        var prefixes: [String] = []
        var token: String?
        repeat {
            let page = try await list(
                prefix: prefix, delimiter: delimiter, startAfter: startAfter,
                continuationToken: token, maxKeys: nil)
            objects += page.objects
            prefixes += page.commonPrefixes
            token = page.nextContinuationToken
        } while token != nil
        return (objects, prefixes)
    }
}

public enum ObjectStoreError: Error, Equatable, CustomStringConvertible, LocalizedError {
    case notFound(key: String)
    /// The service answered with an error status; `code` and `message` are
    /// from the S3 error document when there is one.
    case http(status: Int, code: String?, message: String?, request: String)
    /// The request did not complete (`URLError` code).
    case transport(code: Int, description: String, request: String)
    case invalidResponse(String)

    public var description: String {
        switch self {
        case .notFound(let key):
            return "Not found in object storage: \(key)"
        case .http(let status, let code, let message, let request):
            let reason = message ?? HTTPURLResponse.localizedString(forStatusCode: status)
            let codePart = code.map { ", \($0)" } ?? ""
            return "Object storage refused \(request): \(reason) (HTTP \(status)\(codePart))"
        case .transport(let code, let description, let request):
            return "Could not reach object storage for \(request): \(description) "
                + "(NSURLErrorDomain \(code))"
        case .invalidResponse(let message):
            return "Unexpected response from object storage: \(message)"
        }
    }

    public var errorDescription: String? { description }
}
