import Foundation
import Synchronization

/// How a request ended that a service answered.
package struct HTTPAnswer: Sendable {
    /// What the request was, for messages: without a URL, whose query can hold a secret.
    var request: String
    var response: HTTPURLResponse
    var body: Data
    var status: Int { response.statusCode }

    /// The service's name for an error. Azure gives it in a header too, which the answer to a
    /// HEAD has as well.
    var errorCode: String? {
        errorDocument?.code ?? response.value(forHTTPHeaderField: "x-ms-error-code")
    }

    var errorDocument: ErrorDocument? { ErrorDocument.parse(body) }

    var error: ObjectStoreError {
        .http(status: status, code: errorCode, message: errorDocument?.message, request: request)
    }

    func etag() throws -> ETag {
        guard let value = response.value(forHTTPHeaderField: "ETag"), !value.isEmpty else {
            throw ObjectStoreError.invalidResponse("no ETag in the answer to \(request)")
        }
        return ETag(rawValue: value)
    }

    func lastModified() throws -> Date {
        guard let date = response.value(forHTTPHeaderField: "Last-Modified")
            .flatMap(HTTPTransport.date)
        else {
            throw ObjectStoreError.invalidResponse(
                "no readable Last-Modified in the answer to \(request)")
        }
        return date
    }
}

/// An `ObjectStore` on a service with a REST API: what S3 and Azure have in common. They
/// answer reads and conditional writes alike, and differ in how a request is made and signed,
/// in the names of errors and in listings.
package protocol HTTPObjectStore: ObjectStore {
    var transport: HTTPTransport { get }

    /// The request for an object, or for the bucket if `key` is empty.
    func request(
        method: String, key: String, query: [(String, String)], headers: [(String, String)],
        body: Data
    ) -> URLRequest

    /// The status of a write that took effect. Any other success says nothing certain.
    static var writtenStatus: Int { get }

    /// Whether an answer says that there is no such object. A bucket that is missing answers
    /// 404 too, and says nothing about its objects.
    func isAbsent(_ answer: HTTPAnswer) -> Bool

    /// Whether an answer says that the object isn't as the request's condition wants it.
    func isRefusal(_ answer: HTTPAnswer) -> Bool

    /// What an answer that is no success says.
    func failure(_ answer: HTTPAnswer) -> ObjectStoreError

    /// Throws if an answer shows that the service can't hold a graph.
    func check(_ answer: HTTPAnswer) throws
}

extension HTTPObjectStore {
    package func failure(_ answer: HTTPAnswer) -> ObjectStoreError { answer.error }
    package func check(_ answer: HTTPAnswer) throws {}

    func request(
        method: String, key: String, query: [(String, String)] = [],
        headers: [(String, String)] = []
    ) -> URLRequest {
        request(method: method, key: key, query: query, headers: headers, body: Data())
    }

    /// From the latest response.
    package func clockOffset() async -> Int64? { transport.offset.value.withLock { $0 } }

    package func put(
        _ key: String, _ content: ObjectContent, if condition: WriteCondition,
        onProgress: @escaping @Sendable (Int64) -> Void
    ) async throws -> WriteResult {
        let body = switch content {
        case .data(let data): data
        case .file(let url): try Data(contentsOf: url, options: .mappedIfSafe)
        }
        let headers: [(String, String)] = switch condition {
        case .none: []
        case .unchanged(let etag): [("If-Match", etag.rawValue)]
        case .absent: [("If-None-Match", "*")]
        }
        let answer = try await transport.send(
            request(method: "PUT", key: key, query: [], headers: headers, body: body),
            content: content, describedAs: "PUT \(key)", onProgress: onProgress)
        if answer.status == Self.writtenStatus { return .written(try answer.etag()) }
        if 200..<300 ~= answer.status {
            throw ObjectStoreError.invalidResponse(
                "HTTP \(answer.status) instead of \(Self.writtenStatus) in the answer to "
                    + answer.request)
        }
        if condition != .none, isRefusal(answer) { return .refused }
        // S3 answers so to If-Match when the object is gone.
        if case .unchanged = condition, isAbsent(answer) { return .refused }
        throw failure(answer)
    }

    package func get(
        _ key: String, unless known: ETag?, limit: Int64?
    ) async throws -> ReadResult {
        let headers = known.map { [("If-None-Match", $0.rawValue)] } ?? []
        let (answer, isWhole) = try await transport.send(
            request(method: "GET", key: key, headers: headers), limit: limit ?? .max,
            describedAs: "GET \(key)")
        switch answer.status {
        case 200:
            try check(answer)
            guard isWhole else {
                return .tooLarge(ObjectInfo(
                    key: key, size: max(answer.response.expectedContentLength, limit! + 1),
                    etag: try answer.etag(), lastModified: try answer.lastModified()))
            }
            return .object(StoredObject(
                data: answer.body, etag: try answer.etag(),
                lastModified: try answer.lastModified()))
        case 304 where known != nil:
            return .unchanged
        case _ where isAbsent(answer):
            return .absent
        default:
            throw failure(answer)
        }
    }

    package func get(
        _ key: String, range: Range<Int64>, of etag: ETag
    ) async throws -> RangeResult {
        let headers = [
            ("Range", "bytes=\(range.lowerBound)-\(range.upperBound - 1)"),
            ("If-Match", etag.rawValue),
        ]
        let answer = try await transport.send(
            request(method: "GET", key: key, headers: headers), describedAs: "GET \(key)")
        switch answer.status {
        case 206:
            guard answer.body.count == range.count else {
                throw ObjectStoreError.invalidResponse(
                    "\(answer.body.count) bytes instead of \(range.count) in the answer to "
                        + answer.request)
            }
            return .bytes(answer.body)
        case 200:
            throw ObjectStoreError.invalidResponse(
                "the whole object instead of a part in the answer to \(answer.request)")
        case _ where isRefusal(answer):
            return .changed
        case _ where isAbsent(answer):
            return .absent
        default:
            throw failure(answer)
        }
    }

    package func head(_ key: String) async throws -> ObjectInfo? {
        let answer = try await transport.send(
            request(method: "HEAD", key: key), describedAs: "HEAD \(key)")
        if isAbsent(answer) { return nil }
        guard answer.status == 200 else { throw failure(answer) }
        try check(answer)
        guard let size = answer.response.value(forHTTPHeaderField: "Content-Length")
            .flatMap({ Int64($0) })
        else {
            throw ObjectStoreError.invalidResponse(
                "no Content-Length in the answer to \(answer.request)")
        }
        return ObjectInfo(
            key: key, size: size, etag: try answer.etag(),
            lastModified: try answer.lastModified())
    }

    package func delete(_ key: String) async throws {
        let answer = try await transport.send(
            request(method: "DELETE", key: key), describedAs: "DELETE \(key)")
        guard 200..<300 ~= answer.status || isAbsent(answer) else { throw failure(answer) }
    }

    /// The answer to the request for a page of a listing.
    func listing(prefix: String, query: [(String, String)]) async throws -> Data {
        let answer = try await transport.send(
            request(method: "GET", key: "", query: query), describedAs: "LIST \(prefix)")
        guard 200..<300 ~= answer.status else { throw failure(answer) }
        return answer.body
    }
}

/// Sends the requests of a store, and keeps how far the service's clock is off.
package struct HTTPTransport: Sendable {
    let session: URLSession
    let now: @Sendable () -> Date
    let offset = OffsetBox()

    /// The shared session of the system opens only six connections to a service
    /// that has no HTTP/2, and requests beyond them would wait. Segments, files and uploads
    /// are under way at the same time.
    package static let session: URLSession = {
        let configuration = URLSessionConfiguration.default
        configuration.urlCache = nil
        // If nothing is sent or received for so long, a request fails. For all of it, the default
        // of 7 days stays, since a large file on a slow connection can rightly take hours.
        configuration.timeoutIntervalForRequest = 60
        // As many as an engine makes requests at once: for segments, for pinned files and those of
        // clients, and uploads. Waiting for a connection counts as time in which nothing moves.
        configuration.httpMaximumConnectionsPerHost = 3 * RemoteGraph.fetchesInFlight + 4
        return URLSession(configuration: configuration)
    }()

    /// A request for `/<bucket>/<key>` at an endpoint, which has a path of its own on some
    /// services. The query is encoded already.
    static func request(
        method: String, endpoint: URL, bucket: String, key: String, percentEncodedQuery: String
    ) -> URLRequest {
        var components = URLComponents()
        components.scheme = endpoint.scheme
        components.host = endpoint.host()
        components.port = endpoint.port
        components.percentEncodedPath = SigV4Signer.encodePath(
            path(endpoint: endpoint, bucket: bucket, key: key))
        if !percentEncodedQuery.isEmpty { components.percentEncodedQuery = percentEncodedQuery }
        // A local cache must not answer for the store, and a compressed answer
        // could carry another ETag.
        var request = URLRequest(
            url: components.url!, cachePolicy: .reloadIgnoringLocalAndRemoteCacheData)
        request.setValue("identity", forHTTPHeaderField: "Accept-Encoding")
        request.httpMethod = method
        if method == "PUT" {
            request.setValue("application/octet-stream", forHTTPHeaderField: "Content-Type")
        }
        return request
    }

    static func path(endpoint: URL, bucket: String, key: String) -> String {
        let base = endpoint.path(percentEncoded: false)
        return (base.hasSuffix("/") ? String(base.dropLast()) : base)
            + "/\(bucket)" + (key.isEmpty ? "" : "/\(key)")
    }

    /// Sends a request, a PUT with the `content` whose hash it has.
    /// - Parameter limit: a body with more bytes isn't downloaded.
    /// - Returns: also whether the answer has its whole body.
    func send(
        _ request: URLRequest, content: ObjectContent? = nil, limit: Int64,
        describedAs description: String, onProgress: @escaping @Sendable (Int64) -> Void = { _ in }
    ) async throws -> (HTTPAnswer, isWhole: Bool) {
        let delegate = RequestDelegate(onProgress: onProgress)
        let start = now()
        var data: Data?
        let response: URLResponse
        do {
            switch content {
            case nil where limit < .max:
                let (bytes, start) = try await session.bytes(
                    for: request, delegate: delegate)
                response = start
                // An array takes a byte with far less work than `Data` does.
                var body: [UInt8]? = []
                // The length is unknown (-1) if the service doesn't say it.
                if response.expectedContentLength > limit { body = nil }
                if body != nil {
                    for try await byte in bytes {
                        body!.append(byte)
                        if body!.count > limit { body = nil; break }
                    }
                }
                if body == nil { bytes.task.cancel() }
                data = body.map { Data($0) }
            case nil: (data, response) = try await session.data(for: request, delegate: delegate)
            case .data(let body):
                (data, response) = try await session.upload(
                    for: request, from: body, delegate: delegate)
            case .file(let url):
                (data, response) = try await session.upload(
                    for: request, fromFile: url, delegate: delegate)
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
        if let header = http.value(forHTTPHeaderField: "Date"), let date = Self.date(header) {
            let end = now()
            offset.value.withLock {
                let last = $0.map { TimeInterval($0) / 1_000 } ?? 0
                let seconds = Self.offset(of: date, from: start, to: end, last: last)
                $0 = Int64((seconds * 1_000).rounded())
            }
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
        return (
            HTTPAnswer(request: description, response: http, body: data ?? Data()), data != nil)
    }

    func send(
        _ request: URLRequest, content: ObjectContent? = nil, describedAs description: String,
        onProgress: @escaping @Sendable (Int64) -> Void = { _ in }
    ) async throws -> HTTPAnswer {
        try await send(
            request, content: content, limit: .max, describedAs: description,
            onProgress: onProgress).0
    }

    /// How far this device's clock is ahead of that of a service, which named this time during a
    /// request. When that was isn't known: a body can take minutes to come afterwards, and the
    /// content of a PUT to go up before. So it is the last one if that explains the time, which comes
    /// in whole seconds, and otherwise the least that does.
    static func offset(
        of date: Date, from start: Date, to end: Date, last: TimeInterval
    ) -> TimeInterval {
        let possible = start.timeIntervalSince(date) - 1...max(start, end).timeIntervalSince(date) + 1
        if possible.contains(last) { return last }
        if date > end { return end.timeIntervalSince(date) }
        return max(0, start.timeIntervalSince(date))
    }

    /// Parses an HTTP date (`Tue, 21 Oct 2026 07:00:00 GMT`).
    static func date(_ text: String) -> Date? { dateFormatter().date(from: text) }

    static func dateFormatter() -> DateFormatter {
        let formatter = DateFormatter()
        formatter.locale = Locale(identifier: "en_US_POSIX")
        formatter.timeZone = TimeZone(identifier: "GMT")
        formatter.dateFormat = "EEE, dd MMM yyyy HH:mm:ss zzz"
        return formatter
    }
}

final class OffsetBox: Sendable {
    let value = Mutex<Int64?>(nil)
}

/// `<Error><Code>…</Code><Message>…</Message></Error>`, on S3 and on Azure.
struct ErrorDocument {
    var code: String?
    var message: String?

    static func parse(_ data: Data) -> ErrorDocument? {
        guard !data.isEmpty else { return nil }
        let delegate = FlatXMLCollector(fields: ["Code", "Message"])
        let parser = XMLParser(data: data)
        parser.shouldProcessNamespaces = true
        parser.delegate = delegate
        guard parser.parse() else { return nil }
        return ErrorDocument(code: delegate.values["Code"], message: delegate.values["Message"])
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

/// Follows how the content of one request is sent, and keeps the request where it is: a
/// redirect could take what it has to another host, and no service that works sends one.
private final class RequestDelegate: NSObject, URLSessionTaskDelegate {
    private let onProgress: @Sendable (Int64) -> Void

    init(onProgress: @escaping @Sendable (Int64) -> Void) { self.onProgress = onProgress }

    func urlSession(
        _ session: URLSession, task: URLSessionTask, didSendBodyData bytesSent: Int64,
        totalBytesSent: Int64, totalBytesExpectedToSend: Int64
    ) { onProgress(totalBytesSent) }

    func urlSession(
        _ session: URLSession, task: URLSessionTask,
        willPerformHTTPRedirection response: HTTPURLResponse, newRequest request: URLRequest
    ) async -> URLRequest? { nil }
}
