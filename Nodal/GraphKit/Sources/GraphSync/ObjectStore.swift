import Foundation

/// The version of an object, as the store names it. A write with other bytes
/// always changes it. Whether a write with equal bytes does depends on the
/// store: it doesn't on S3, and does on Azure.
public struct ETag: RawRepresentable, Hashable, Sendable, CustomStringConvertible {
    /// Exactly as the store gave it, quotation marks included.
    public var rawValue: String

    public init(rawValue: String) { self.rawValue = rawValue }

    public var description: String { rawValue }
}

/// An object in a listing or a HEAD response.
public struct ObjectInfo: Sendable, Equatable {
    public var key: String
    public var size: Int64
    public var etag: ETag
    /// When it was last written, by the store's clock.
    public var lastModified: Date

    public init(key: String, size: Int64, etag: ETag, lastModified: Date) {
        self.key = key
        self.size = size
        self.etag = etag
        self.lastModified = lastModified
    }
}

/// An object as it was read.
public struct StoredObject: Sendable, Equatable {
    public var data: Data
    public var etag: ETag
    public var lastModified: Date

    public init(data: Data, etag: ETag, lastModified: Date) {
        self.data = data
        self.etag = etag
        self.lastModified = lastModified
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

/// What a write uploads.
public enum ObjectContent: Sendable {
    case data(Data)
    /// The content of a file, which must not change during the request.
    case file(URL)
}

/// What must hold of the object at the moment it is written.
public enum WriteCondition: Sendable, Equatable {
    /// Nothing: for objects whose name holds one plaintext.
    case none
    /// It is still this version (`If-Match`).
    case unchanged(ETag)
    /// There is none (`If-None-Match: *`).
    case absent
}

/// The answer to a write. A write whose outcome is unclear throws instead
/// (see `ObjectStoreError.mayHaveWritten`).
public enum WriteResult: Sendable, Equatable {
    case written(ETag)
    /// The condition did not hold, and nothing was written.
    case refused
}

/// The answer to a read of a whole object.
public enum ReadResult: Sendable, Equatable {
    case object(StoredObject)
    /// It is still the version that the reader has.
    case unchanged
    case absent
    /// It is larger than the reader takes, and wasn't downloaded.
    case tooLarge(ObjectInfo)
}

/// The answer to a read of part of an object.
public enum RangeResult: Sendable, Equatable {
    case bytes(Data)
    /// The object is no longer the version asked for.
    case changed
    case absent
}

/// The operations the sync engine needs from object storage.
public protocol ObjectStore: Sendable {
    /// Makes the bucket if it is a directory that isn't there. Only for a person's step that begins
    /// one, since later the directory's drive may just not be connected.
    func create() async throws
    /// Writes an object if `condition` holds, checked atomically with the
    /// write.
    /// - Parameter onProgress: called when a part of the content has been sent, by a
    ///   store for which that takes time, with the number of bytes that have been.
    func put(
        _ key: String, _ content: ObjectContent, if condition: WriteCondition,
        onProgress: @escaping @Sendable (Int64) -> Void
    ) async throws -> WriteResult
    /// Reads an object, unless it is still the version `known`. Of one with
    /// more bytes than `limit`, if there is a limit, it gives only the size. A
    /// download that ends early throws.
    func get(_ key: String, unless known: ETag?, limit: Int64?) async throws -> ReadResult
    /// Reads the bytes `range` (not empty, and within the object) of the
    /// version `etag`.
    func get(_ key: String, range: Range<Int64>, of etag: ETag) async throws -> RangeResult
    /// nil if there is no such object.
    func head(_ key: String) async throws -> ObjectInfo?
    /// Succeeds if there is no such object.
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
    /// The user makes the bucket of a service.
    public func create() async throws {}

    /// No clock to compare with (a local directory, for example).
    public func clockOffset() async -> Int64? { nil }

    public func put(
        _ key: String, _ content: ObjectContent, if condition: WriteCondition
    ) async throws -> WriteResult {
        try await put(key, content, if: condition) { _ in }
    }

    /// Writes an object whatever is there, and gives its new version.
    @discardableResult
    public func put(
        _ key: String, _ content: ObjectContent, onProgress: @escaping @Sendable (Int64) -> Void = { _ in }
    ) async throws -> ETag {
        switch try await put(key, content, if: .none, onProgress: onProgress) {
        case .written(let etag): return etag
        case .refused:
            throw ObjectStoreError.invalidResponse(
                "the write of \(key) was refused for a condition that it did not have")
        }
    }

    public func get(_ key: String, unless known: ETag?) async throws -> ReadResult {
        try await get(key, unless: known, limit: nil)
    }

    /// Reads an object; nil if there is none.
    public func get(_ key: String) async throws -> StoredObject? {
        switch try await get(key, unless: nil) {
        case .object(let object): return object
        case .absent: return nil
        case .unchanged, .tooLarge:
            throw ObjectStoreError.invalidResponse(
                "\(key) was refused for a condition that the read did not have")
        }
    }

    /// Hands on a listing page by page. Throws if it gets nowhere.
    func forEachPage(
        prefix: String, delimiter: String? = nil, startAfter: String? = nil,
        isolation: isolated (any Actor)? = #isolation,
        _ body: (ListPage) async throws -> Void
    ) async throws {
        var token: String?
        var progress = ListingProgress(prefix: prefix)
        repeat {
            let page = try await list(
                prefix: prefix, delimiter: delimiter, startAfter: startAfter,
                continuationToken: token, maxKeys: nil)
            try await body(page)
            token = try progress.token(after: page)
        } while token != nil
    }

    /// The first page of a listing that has an object, or its last page. A page can be empty
    /// before the end of the listing, as it may be on Azure where it passes older versions, which
    /// aren't shown. So that these don't make many small pages, only the first has the limit.
    /// - Parameter maxKeys: the most keys of the first page, which mostly is the only one.
    func firstPage(
        prefix: String, startAfter: String? = nil, maxKeys: Int
    ) async throws -> ListPage {
        var page = ListPage(objects: [], commonPrefixes: [], nextContinuationToken: nil)
        var progress = ListingProgress(prefix: prefix)
        repeat {
            page = try await list(
                prefix: prefix, delimiter: nil, startAfter: startAfter,
                continuationToken: page.nextContinuationToken,
                maxKeys: page.nextContinuationToken == nil ? maxKeys : nil)
        } while try page.objects.isEmpty && progress.token(after: page) != nil
        return page
    }

    /// Every page of a listing, concatenated.
    public func listAll(
        prefix: String, delimiter: String? = nil, startAfter: String? = nil
    ) async throws -> (objects: [ObjectInfo], commonPrefixes: [String]) {
        var objects: [ObjectInfo] = []
        var prefixes: [String] = []
        try await forEachPage(prefix: prefix, delimiter: delimiter, startAfter: startAfter) {
            objects += $0.objects
            prefixes += $0.commonPrefixes
        }
        return (objects, prefixes)
    }
}

/// Ends a listing whose pages would go on for ever, since the engine sends no edits while
/// it lists.
struct ListingProgress {
    /// A page can be empty before the end of a listing, but surely not so many in a row.
    static let mostEmptyPages = 1_000
    let prefix: String
    private var tokens: Set<String> = []
    private var emptyPages = 0

    init(prefix: String) { self.prefix = prefix }

    /// The token of the next page, or nil after the last one.
    mutating func token(after page: ListPage) throws -> String? {
        guard let token = page.nextContinuationToken else { return nil }
        emptyPages = page.objects.isEmpty && page.commonPrefixes.isEmpty ? emptyPages + 1 : 0
        guard tokens.insert(token).inserted, emptyPages < Self.mostEmptyPages else {
            throw ObjectStoreError.invalidResponse(
                "the listing for \(prefix) seems to have no end, since its pages repeat or stay "
                    + "empty (endless-listing)")
        }
        return token
    }
}

extension ListPage {
    /// The page of a listing over `keys`, for the stores that list by
    /// themselves. Keys are ordered by their UTF-8 bytes, as in S3, and the
    /// continuation token is the last key or common prefix returned. `info`
    /// gives nil for an object that has gone meanwhile.
    static func page(
        of keys: some Sequence<String>, prefix: String, delimiter: String?,
        startAfter: String?, continuationToken: String?, limit: Int,
        info: (String) throws -> ObjectInfo?
    ) rethrows -> ListPage {
        func less(_ a: String, _ b: String) -> Bool {
            a.utf8.lexicographicallyPrecedes(b.utf8)
        }
        let after = continuationToken ?? startAfter ?? ""
        let sorted = keys
            .filter { $0.utf8.starts(with: prefix.utf8) && less(after, $0) }
            .sorted(by: less)
        var page = ListPage(objects: [], commonPrefixes: [], nextContinuationToken: nil)
        var lastPrefix: String?
        var lastReturned: String?
        for key in sorted {
            var common: String?
            if let delimiter, !delimiter.isEmpty,
                let range = key.dropFirst(prefix.count).range(of: delimiter)
            {
                let p = String(key[..<range.upperBound])
                if p == lastPrefix || !less(after, p) { continue }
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
            } else if let info = try info(key) {
                lastReturned = key
                page.objects.append(info)
            }
        }
        return page
    }
}

public enum ObjectStoreError: Error, Equatable, CustomStringConvertible, LocalizedError {
    /// The service answered with an error status; `code` and `message` are
    /// from the error document when there is one.
    case http(status: Int, code: String?, message: String?, request: String)
    /// The request did not complete (`URLError` code).
    case transport(code: Int, description: String, request: String)
    case invalidResponse(String)
    /// The bucket can't hold a graph, and the text says why.
    case unsuitable(String)
    /// The directory of a `file:` bucket isn't there.
    case folderMissing(String)
    case folderNotPermitted(String, errno: Int32)

    /// Whether a write that failed with this may have taken effect all the
    /// same, or may still: the response was lost, or the service answered
    /// 409, 429 or a server error, none of which says what became of the
    /// object, or that the request didn't arrive as a whole. Otherwise the service refused the request itself, for
    /// example for its credentials.
    public var mayHaveWritten: Bool {
        switch self {
        case .http(let status, let code, _, _):
            return status == 408 || status == 409 || status == 429 || status >= 500
                || code.map(Self.codesOfACutRequest.contains) == true
        case .transport, .invalidResponse:
            return true
        case .folderMissing, .folderNotPermitted:  // it can be so since the write
            return true
        case .unsuitable:
            return false
        }
    }

    /// What services answer with status 400, as if the request were wrong, when the connection was
    /// too slow or lost: the first one S3, the others R2.
    static let codesOfACutRequest: Set = ["RequestTimeout", "IncompleteBody", "ClientDisconnect"]

    /// Whether the bucket gave no answer, so that the error says nothing of the object.
    var isUnreachable: Bool {
        switch self {
        case .transport, .folderMissing: true
        default: false
        }
    }

    static let folderMissingCode = "(bucket-folder-missing)"

    /// Whether other credentials can help. Services also answer 400 to some that they don't know,
    /// for example to an access key id of a wrong length.
    package var mayBeForTheCredentials: Bool {
        guard case .http(let status, _, _, _) = self else { return false }
        return [400, 401, 403].contains(status)
    }

    /// Whether the service refused the object for its size, so that others can still go.
    var isAboutTheSize: Bool {
        guard case .http(let status, let code, _, _) = self else { return false }
        return status == 413 || code == "EntityTooLarge"
    }

    public var description: String {
        switch self {
        case .http(let status, let code, let message, let request):
            let reason = message ?? HTTPURLResponse.localizedString(forStatusCode: status)
            let codePart = code.map { ", \($0)" } ?? ""
            return "Object storage refused \(request): \(reason) (HTTP \(status)\(codePart))"
        case .transport(let code, let description, let request):
            return "Could not reach object storage for \(request): \(description) "
                + "(NSURLErrorDomain \(code))"
        case .invalidResponse(let message):
            return "Unexpected response from object storage: \(message)"
        case .unsuitable(let message):
            return "This bucket can't hold a graph: \(message)"
        case .folderMissing(let path):
            return "Could not reach the bucket in \(path): its folder, or the drive that it is on, "
                + "isn't there, or the folder lacks the file .lock. A graph that syncs with it goes "
                + "on by itself once it is back. If you moved the folder, move it back. Only if its "
                + "drive is connected, and the folder is a copy without .lock or the bucket is lost "
                + "for good, make the empty file "
                + "\(path)/.lock, with its folder, and then run ge sync repair "
                + Self.folderMissingCode
        case .folderNotPermitted(let path, let code):
            return "Could not use the bucket in \(path): its permissions are wrong, or the drive "
                + "that it is on isn't connected (errno \(code))"
        }
    }

    public var errorDescription: String? { description }
}
