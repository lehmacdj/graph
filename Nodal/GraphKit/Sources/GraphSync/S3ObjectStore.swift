import Foundation
import Synchronization

/// Where a graph's objects live.
public struct S3Configuration: Sendable, Equatable {
    /// For example `https://<account>.r2.cloudflarestorage.com`.
    public var endpoint: URL
    public var bucket: String
    /// `auto` for R2.
    public var region: String

    public init(endpoint: URL, bucket: String, region: String) {
        self.endpoint = endpoint
        self.bucket = bucket
        self.region = region
    }
}

/// An `ObjectStore` on an S3-compatible service (Cloudflare R2 is the
/// primary target), with path-style addressing and SigV4 signing.
public struct S3ObjectStore: ObjectStore {
    public let configuration: S3Configuration
    private let signer: SigV4Signer
    private let session: URLSession
    private let now: @Sendable () -> Date
    private let offset = OffsetBox()

    public init(
        configuration: S3Configuration, credentials: S3Credentials,
        session: URLSession = S3ObjectStore.session, now: @escaping @Sendable () -> Date = Date.init
    ) {
        self.configuration = configuration
        self.signer = SigV4Signer(credentials: credentials, region: configuration.region)
        self.session = session
        self.now = now
    }

    /// The shared session of the system opens only six connections to a service
    /// that has no HTTP/2, and requests beyond them would wait.
    public static let session: URLSession = {
        let configuration = URLSessionConfiguration.default
        configuration.urlCache = nil
        configuration.httpMaximumConnectionsPerHost = RemoteGraph.fetchesInFlight + 4
        return URLSession(configuration: configuration)
    }()

    // MARK: Requests

    /// Builds and signs a request for `/<bucket>/<key>` (path-style). The
    /// signature covers the body by its hash, not the additional `headers`.
    func request(
        method: String, key: String, query: [(String, String)] = [],
        headers: [(String, String)] = [], body: Data = Data()
    ) -> URLRequest {
        let endpoint = configuration.endpoint
        let basePath = endpoint.path(percentEncoded: false)
        let path = (basePath.hasSuffix("/") ? String(basePath.dropLast()) : basePath)
            + "/\(configuration.bucket)" + (key.isEmpty ? "" : "/\(key)")
        var components = URLComponents()
        components.scheme = endpoint.scheme
        components.host = endpoint.host()
        components.port = endpoint.port
        components.percentEncodedPath = SigV4Signer.encodePath(path)
        if !query.isEmpty {
            components.percentEncodedQuery = SigV4Signer.canonicalQuery(query)
        }
        var host = endpoint.host() ?? ""
        if let port = endpoint.port, !(endpoint.scheme == "https" && port == 443),
            !(endpoint.scheme == "http" && port == 80)
        {
            host += ":\(port)"
        }
        let payloadHash = SigV4Signer.sha256Hex(body)
        let signature = signer.sign(
            .init(method: method, path: path, query: query, headers: [("host", host)],
                  payloadHash: payloadHash),
            date: now())
        // A local cache must not answer for the store, and a compressed answer
        // could carry another ETag.
        var request = URLRequest(
            url: components.url!, cachePolicy: .reloadIgnoringLocalAndRemoteCacheData)
        request.setValue("identity", forHTTPHeaderField: "Accept-Encoding")
        request.httpMethod = method
        for (name, value) in signature.headers {
            request.setValue(value, forHTTPHeaderField: name)
        }
        for (name, value) in headers {
            request.setValue(value, forHTTPHeaderField: name)
        }
        if method == "PUT" {
            request.setValue("application/octet-stream", forHTTPHeaderField: "Content-Type")
        }
        return request
    }

    /// Sends a request, a PUT with the `content` whose hash it was signed for.
    /// - Parameter limit: a body with more bytes isn't downloaded, and nil comes
    ///   in its place.
    private func send(
        _ request: URLRequest, content: ObjectContent? = nil, limit: Int64,
        describedAs description: String, onProgress: @escaping @Sendable () -> Void = {}
    ) async throws -> (Data?, HTTPURLResponse) {
        let progress = UploadProgress(onProgress: onProgress)
        var data: Data?
        let response: URLResponse
        do {
            switch content {
            case nil where limit < .max:
                let (bytes, start) = try await session.bytes(for: request)
                response = start
                data = Data()
                // The length is unknown (-1) if the service doesn't say it.
                if response.expectedContentLength > limit { data = nil }
                if data != nil {
                    for try await byte in bytes {
                        data!.append(byte)
                        if data!.count > limit { data = nil; break }
                    }
                }
                if data == nil { bytes.task.cancel() }
            case nil: (data, response) = try await session.data(for: request)
            case .data(let body):
                (data, response) = try await session.upload(
                    for: request, from: body, delegate: progress)
            case .file(let url):
                (data, response) = try await session.upload(
                    for: request, fromFile: url, delegate: progress)
            }
        } catch let error as URLError where error.code == .cancelled && Task.isCancelled {
            throw CancellationError()
        } catch let error as URLError {
            throw ObjectStoreError.transport(
                code: error.code.rawValue, description: error.localizedDescription,
                request: description)
        }
        guard let http = response as? HTTPURLResponse else {
            throw ObjectStoreError.invalidResponse("not an HTTP response to \(description)")
        }
        if let header = http.value(forHTTPHeaderField: "Date"),
            let date = S3ObjectStore.httpDate(header)
        {
            let ms = (now().timeIntervalSince1970 - date.timeIntervalSince1970) * 1000
            offset.value.withLock { $0 = Int64(ms.rounded()) }
        }
        // Otherwise the missing bytes would look like a damaged object.
        if let data, request.httpMethod == "GET", 200..<300 ~= http.statusCode,
            http.expectedContentLength >= 0,
            http.expectedContentLength != data.count
        {
            throw ObjectStoreError.invalidResponse(
                "\(data.count) bytes instead of \(http.expectedContentLength) in the answer to "
                    + description)
        }
        return (data, http)
    }

    private func send(
        _ request: URLRequest, content: ObjectContent? = nil, describedAs description: String,
        onProgress: @escaping @Sendable () -> Void = {}
    ) async throws -> (Data, HTTPURLResponse) {
        let (data, response) = try await send(
            request, content: content, limit: .max, describedAs: description,
            onProgress: onProgress)
        return (data!, response)  // only a limit leaves it out
    }

    private func failure(
        _ data: Data, _ response: HTTPURLResponse, _ description: String
    ) -> ObjectStoreError {
        let document = S3ErrorDocument.parse(data)
        return .http(
            status: response.statusCode, code: document?.code, message: document?.message,
            request: description)
    }

    /// Parses an HTTP date (`Tue, 21 Oct 2026 07:00:00 GMT`).
    static func httpDate(_ text: String) -> Date? {
        let formatter = DateFormatter()
        formatter.locale = Locale(identifier: "en_US_POSIX")
        formatter.timeZone = TimeZone(identifier: "GMT")
        formatter.dateFormat = "EEE, dd MMM yyyy HH:mm:ss zzz"
        return formatter.date(from: text)
    }

    // MARK: ObjectStore

    /// From the `Date` header of the latest response; the header has
    /// one-second resolution.
    public func clockOffset() async -> Int64? { offset.value.withLock { $0 } }

    /// The ETag of a response, which every S3-compatible store sends.
    private func etag(
        _ response: HTTPURLResponse, _ description: String
    ) throws -> ETag {
        guard let value = response.value(forHTTPHeaderField: "ETag"), !value.isEmpty else {
            throw ObjectStoreError.invalidResponse("no ETag in the answer to \(description)")
        }
        return ETag(rawValue: value)
    }

    private func lastModified(
        _ response: HTTPURLResponse, _ description: String
    ) throws -> Date {
        guard let date = response.value(forHTTPHeaderField: "Last-Modified")
            .flatMap(Self.httpDate)
        else {
            throw ObjectStoreError.invalidResponse(
                "no readable Last-Modified in the answer to \(description)")
        }
        return date
    }

    /// Whether an answer says that there is no such object. A bucket that is
    /// missing answers 404 too, and says nothing about its objects.
    private func isAbsent(_ response: HTTPURLResponse, _ body: Data) -> Bool {
        response.statusCode == 404 && S3ErrorDocument.parse(body)?.code != "NoSuchBucket"
    }

    public func put(
        _ key: String, _ content: ObjectContent, if condition: WriteCondition,
        onProgress: @escaping @Sendable () -> Void
    ) async throws -> WriteResult {
        let description = "PUT \(key)"
        let body = switch content {
        case .data(let data): data
        case .file(let url): try Data(contentsOf: url, options: .mappedIfSafe)
        }
        let headers: [(String, String)] = switch condition {
        case .none: []
        case .unchanged(let etag): [("If-Match", etag.rawValue)]
        case .absent: [("If-None-Match", "*")]
        }
        let (answer, response) = try await send(
            request(method: "PUT", key: key, headers: headers, body: body), content: content,
            describedAs: description, onProgress: onProgress)
        switch response.statusCode {
        case 200..<300:
            return .written(try etag(response, description))
        case 412 where condition != .none:
            return .refused
        case 404:
            // S3 answers so to If-Match when the object is gone.
            if case .unchanged = condition, isAbsent(response, answer) { return .refused }
            throw failure(answer, response, description)
        default:
            throw failure(answer, response, description)
        }
    }

    public func get(
        _ key: String, unless known: ETag?, limit: Int64?
    ) async throws -> ReadResult {
        let description = "GET \(key)"
        let headers = known.map { [("If-None-Match", $0.rawValue)] } ?? []
        let (download, response) = try await send(
            request(method: "GET", key: key, headers: headers), limit: limit ?? .max,
            describedAs: description)
        let body = download ?? Data()
        switch response.statusCode {
        case 200 where download == nil:
            return .tooLarge(ObjectInfo(
                key: key, size: max(response.expectedContentLength, limit! + 1),
                etag: try etag(response, description),
                lastModified: try lastModified(response, description)))
        case 200:
            return .object(StoredObject(
                data: body, etag: try etag(response, description),
                lastModified: try lastModified(response, description)))
        case 304 where known != nil:
            return .unchanged
        case _ where isAbsent(response, body):
            return .absent
        default:
            throw failure(body, response, description)
        }
    }

    public func get(
        _ key: String, range: Range<Int64>, of etag: ETag
    ) async throws -> RangeResult {
        let description = "GET \(key)"
        let headers = [
            ("Range", "bytes=\(range.lowerBound)-\(range.upperBound - 1)"),
            ("If-Match", etag.rawValue),
        ]
        let (body, response) = try await send(
            request(method: "GET", key: key, headers: headers), describedAs: description)
        switch response.statusCode {
        case 206:
            guard body.count == range.count else {
                throw ObjectStoreError.invalidResponse(
                    "\(body.count) bytes instead of \(range.count) in the answer to "
                        + description)
            }
            return .bytes(body)
        case 200:
            throw ObjectStoreError.invalidResponse(
                "the whole object instead of a part in the answer to \(description)")
        case 412:
            return .changed
        case _ where isAbsent(response, body):
            return .absent
        default:
            throw failure(body, response, description)
        }
    }

    public func head(_ key: String) async throws -> ObjectInfo? {
        let description = "HEAD \(key)"
        let (body, response) = try await send(
            request(method: "HEAD", key: key), describedAs: description)
        // Without a body, a missing bucket looks the same.
        if response.statusCode == 404 { return nil }
        guard response.statusCode == 200 else {
            throw failure(body, response, description)
        }
        guard let size = response.value(forHTTPHeaderField: "Content-Length")
            .flatMap({ Int64($0) })
        else {
            throw ObjectStoreError.invalidResponse(
                "no Content-Length in the answer to \(description)")
        }
        return ObjectInfo(
            key: key, size: size, etag: try etag(response, description),
            lastModified: try lastModified(response, description))
    }

    public func delete(_ key: String) async throws {
        let description = "DELETE \(key)"
        let (body, response) = try await send(
            request(method: "DELETE", key: key), describedAs: description)
        guard (200..<300).contains(response.statusCode) || isAbsent(response, body) else {
            throw failure(body, response, description)
        }
    }

    public func list(
        prefix: String, delimiter: String?, startAfter: String?,
        continuationToken: String?, maxKeys: Int?
    ) async throws -> ListPage {
        var query: [(String, String)] = [("list-type", "2"), ("prefix", prefix)]
        if let delimiter { query.append(("delimiter", delimiter)) }
        if let startAfter { query.append(("start-after", startAfter)) }
        if let continuationToken { query.append(("continuation-token", continuationToken)) }
        if let maxKeys { query.append(("max-keys", String(maxKeys))) }
        let description = "LIST \(prefix)"
        let (body, response) = try await send(
            request(method: "GET", key: "", query: query), describedAs: description)
        guard (200..<300).contains(response.statusCode) else {
            throw failure(body, response, description)
        }
        guard let page = ListBucketResultParser.parse(body) else {
            throw ObjectStoreError.invalidResponse("unreadable listing for \(prefix)")
        }
        return page
    }
}

private final class OffsetBox: Sendable {
    let value = Mutex<Int64?>(nil)
}

// MARK: XML

/// `<Error><Code>…</Code><Message>…</Message></Error>`
struct S3ErrorDocument {
    var code: String?
    var message: String?

    static func parse(_ data: Data) -> S3ErrorDocument? {
        guard !data.isEmpty else { return nil }
        let delegate = FlatXMLCollector(fields: ["Code", "Message"])
        let parser = XMLParser(data: data)
        parser.shouldProcessNamespaces = true
        parser.delegate = delegate
        guard parser.parse() else { return nil }
        return S3ErrorDocument(code: delegate.values["Code"], message: delegate.values["Message"])
    }
}

private final class FlatXMLCollector: NSObject, XMLParserDelegate {
    let fields: Set<String>
    var values: [String: String] = [:]
    private var current: String?
    private var text = ""

    init(fields: Set<String>) { self.fields = fields }

    func parser(
        _ parser: XMLParser, didStartElement name: String, namespaceURI: String?,
        qualifiedName: String?, attributes: [String: String] = [:]
    ) {
        current = fields.contains(name) ? name : nil
        text = ""
    }

    func parser(_ parser: XMLParser, foundCharacters string: String) { text += string }

    func parser(
        _ parser: XMLParser, didEndElement name: String, namespaceURI: String?,
        qualifiedName: String?
    ) {
        if name == current, values[name] == nil { values[name] = text }
        current = nil
    }
}

/// Parses a ListObjectsV2 `ListBucketResult`.
enum ListBucketResultParser {
    /// Nil for anything that isn't surely a page of a listing. It must never pass for an
    /// empty one, or a device would say that a full bucket lacks nothing.
    static func parse(_ data: Data) -> ListPage? {
        let delegate = Delegate()
        let parser = XMLParser(data: data)
        parser.shouldProcessNamespaces = true
        parser.delegate = delegate
        guard parser.parse(), !delegate.unreadable, let truncated = delegate.truncated,
            !truncated || delegate.nextToken != nil
        else { return nil }
        return ListPage(
            objects: delegate.objects, commonPrefixes: delegate.prefixes,
            nextContinuationToken: truncated ? delegate.nextToken : nil)
    }

    /// The time of a listing: `2026-10-21T07:00:00.000Z`.
    static func date(_ text: String) -> Date? {
        (try? Date(text, strategy: .iso8601.year().month().day()
            .time(includingFractionalSeconds: true)))
            ?? (try? Date(text, strategy: .iso8601))
    }

    private final class Delegate: NSObject, XMLParserDelegate {
        var objects: [ObjectInfo] = []
        var prefixes: [String] = []
        /// Nil if the document doesn't say it, as one with another root.
        var truncated: Bool?
        var nextToken: String?
        private var path: [String] = []
        private var text = ""
        private var key = ""
        private var size: Int64?
        private var etag: ETag?
        private var lastModified: Date?
        /// Whether an object lacks something that every listing gives.
        var unreadable = false

        func parser(
            _ parser: XMLParser, didStartElement name: String, namespaceURI: String?,
            qualifiedName: String?, attributes: [String: String] = [:]
        ) {
            path.append(name)
            text = ""
            if name == "Contents" { (key, size, etag, lastModified) = ("", nil, nil, nil) }
        }

        func parser(_ parser: XMLParser, foundCharacters string: String) { text += string }

        func parser(
            _ parser: XMLParser, didEndElement name: String, namespaceURI: String?,
            qualifiedName: String?
        ) {
            switch path.joined(separator: "/") {
            case "ListBucketResult/Contents/Key": key = text
            case "ListBucketResult/Contents/Size": size = Int64(text)
            case "ListBucketResult/Contents/ETag": etag = ETag(rawValue: text)
            case "ListBucketResult/Contents/LastModified":
                lastModified = ListBucketResultParser.date(text)
            case "ListBucketResult/Contents":
                if let size, let etag, let lastModified, !key.isEmpty {
                    objects.append(ObjectInfo(
                        key: key, size: size, etag: etag, lastModified: lastModified))
                } else {
                    unreadable = true
                }
            case "ListBucketResult/CommonPrefixes/Prefix": prefixes.append(text)
            case "ListBucketResult/IsTruncated": truncated = ["true": true, "false": false][text]
            case "ListBucketResult/NextContinuationToken": nextToken = text
            default: break
            }
            path.removeLast()
        }
    }
}

/// Follows how the content of one request is sent.
private final class UploadProgress: NSObject, URLSessionTaskDelegate {
    private let onProgress: @Sendable () -> Void

    init(onProgress: @escaping @Sendable () -> Void) { self.onProgress = onProgress }

    func urlSession(
        _ session: URLSession, task: URLSessionTask, didSendBodyData bytesSent: Int64,
        totalBytesSent: Int64, totalBytesExpectedToSend: Int64
    ) { onProgress() }
}
