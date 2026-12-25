import CryptoKit
import Foundation
import Network
import Synchronization
@testable import GraphSync

/// A small S3 service on this machine, for tests: real HTTP in front of an
/// `InMemoryObjectStore`. It checks each signature against what arrived, with
/// code of its own, so that it shares no mistake with `SigV4Signer`.
///
/// What it can't show, since it only does what its author expects of S3, is
/// listed in GraphKit's README.
final class LocalS3Server: Sendable {
    struct Request: Sendable {
        var method: String
        /// As it was sent, still percent-encoded.
        var path: String
        var query: String
        /// By lowercase name.
        var headers: [String: String]
        var body: Data
    }

    struct Response: Sendable {
        var status: Int
        var headers: [String: String] = [:]
        var body = Data()

        static func error(_ status: Int, _ code: String, _ message: String = "") -> Response {
            Response(
                status: status, headers: ["Content-Type": "application/xml"],
                body: Data("""
                    <?xml version="1.0" encoding="UTF-8"?>
                    <Error><Code>\(code)</Code><Message>\(message)</Message></Error>
                    """.utf8))
        }
    }

    /// What happens to a request instead of the usual.
    enum Fault: Sendable {
        case answer(Response)
        /// The connection closes before the request takes effect, or after.
        case drop(afterApplying: Bool)
        /// The answer says that it is longer than what is sent of it.
        case cutShort
    }

    static let credentials = S3Credentials(
        accessKeyID: "TESTKEY", secretAccessKey: "test/secret+key")
    static let region = "auto"
    static let bucket = "graphs"

    let objects: InMemoryObjectStore
    /// How far this server's clock is ahead.
    let clockAhead: TimeInterval
    /// How long it waits after each part of a body.
    let pause: Duration
    private let listener: NWListener
    private let queue = DispatchQueue(label: "LocalS3Server")
    private let faults = Mutex<[Fault]>([])
    private let log = Mutex<[Request]>([])

    var requests: [Request] { log.withLock { $0 } }

    /// The next requests meet these, one each.
    func inject(_ next: Fault...) { faults.withLock { $0 += next } }

    init(
        pageSize: Int = 1000, clockAhead: TimeInterval = 0, pause: Duration = .zero
    ) async throws {
        objects = InMemoryObjectStore(pageSize: pageSize)
        self.clockAhead = clockAhead
        self.pause = pause
        let parameters = NWParameters.tcp
        parameters.requiredLocalEndpoint = .hostPort(host: "127.0.0.1", port: .any)
        listener = try NWListener(using: parameters)
        let (states, continuation) = AsyncStream.makeStream(of: NWListener.State.self)
        listener.stateUpdateHandler = { continuation.yield($0) }
        listener.newConnectionHandler = { [weak self] connection in
            guard let self else { return connection.cancel() }
            connection.start(queue: queue)
            Task { await self.serve(connection) }
        }
        listener.start(queue: queue)
        for await state in states {
            if case .ready = state { return }
            if case .failed(let error) = state { throw error }
        }
    }

    deinit { listener.cancel() }

    var endpoint: URL { URL(string: "http://127.0.0.1:\(listener.port!.rawValue)")! }

    func client(
        credentials: S3Credentials = LocalS3Server.credentials, bucket: String = bucket
    ) -> S3ObjectStore {
        S3ObjectStore(
            configuration: S3Configuration(
                endpoint: endpoint, bucket: bucket, region: Self.region),
            credentials: credentials, session: URLSession(configuration: .ephemeral))
    }

    // MARK: HTTP

    private func serve(_ connection: NWConnection) async {
        defer { connection.cancel() }
        var buffer = Data()
        while let request = try? await read(connection, &buffer) {
            log.withLock { $0.append(request) }
            let fault = faults.withLock { $0.isEmpty ? nil : $0.removeFirst() }
            var response: Response
            var missing = 0
            switch fault {
            case .answer(let answer): response = answer
            case .drop(let afterApplying):
                if afterApplying { _ = await answer(request) }
                return
            case .cutShort:
                response = await answer(request)
                missing = 10
            case nil: response = await answer(request)
            }
            let length = response.headers["Content-Length"] ?? String(response.body.count + missing)
            response.headers["Content-Length"] = response.status == 304 ? nil : length
            response.headers["Date"] = response.headers["Date"]
                ?? Self.httpDate(Date().addingTimeInterval(clockAhead))
            var head = "HTTP/1.1 \(response.status) Status\r\n"
            for (name, value) in response.headers { head += "\(name): \(value)\r\n" }
            let body = request.method == "HEAD" ? Data() : response.body
            await withCheckedContinuation { done in
                connection.send(
                    content: Data((head + "\r\n").utf8) + body,
                    completion: .contentProcessed { _ in done.resume() })
            }
            if missing > 0 { return }
        }
    }

    private static func receive(_ connection: NWConnection) async throws -> Data? {
        try await withCheckedThrowingContinuation { done in
            connection.receive(minimumIncompleteLength: 1, maximumLength: 1 << 20) {
                data, _, _, error in
                if let error { done.resume(throwing: error) } else { done.resume(returning: data) }
            }
        }
    }

    /// The next request of a connection; nil once it has ended.
    private func read(
        _ connection: NWConnection, _ buffer: inout Data
    ) async throws -> Request? {
        let separator = Data("\r\n\r\n".utf8)
        while buffer.range(of: separator) == nil {
            guard let more = try await Self.receive(connection) else { return nil }
            buffer += more
        }
        let end = buffer.range(of: separator)!
        let lines = String(decoding: buffer[..<end.lowerBound], as: UTF8.self)
            .components(separatedBy: "\r\n")
        buffer = Data(buffer[end.upperBound...])
        var headers: [String: String] = [:]
        for line in lines.dropFirst() {
            let parts = line.split(separator: ":", maxSplits: 1)
            headers[parts[0].lowercased()] = parts.count < 2
                ? "" : parts[1].trimmingCharacters(in: .whitespaces)
        }
        let length = headers["content-length"].flatMap { Int($0) } ?? 0
        while buffer.count < length {
            guard let more = try await Self.receive(connection) else { return nil }
            buffer += more
            if pause > .zero { try await Task.sleep(for: pause) }
        }
        let body = Data(buffer.prefix(length))
        buffer = Data(buffer.dropFirst(length))
        let start = lines[0].split(separator: " ")
        let target = start[1].split(separator: "?", maxSplits: 1)
        return Request(
            method: String(start[0]), path: String(target[0]),
            query: target.count > 1 ? String(target[1]) : "", headers: headers, body: body)
    }

    static func httpDate(_ date: Date) -> String {
        let formatter = DateFormatter()
        formatter.locale = Locale(identifier: "en_US_POSIX")
        formatter.timeZone = TimeZone(identifier: "GMT")
        formatter.dateFormat = "EEE, dd MMM yyyy HH:mm:ss 'GMT'"
        return formatter.string(from: date)
    }

    // MARK: Signatures

    private static func hex(_ bytes: some Sequence<UInt8>) -> String {
        bytes.map { String(format: "%02x", $0) }.joined()
    }

    /// What is wrong with a request's signature, by the text of AWS's
    /// "Signature Version 4" for S3; nil if it is right.
    private func refusal(of request: Request) -> Response? {
        let headers = request.headers
        guard let authorization = headers["authorization"],
            let time = headers["x-amz-date"], let hash = headers["x-amz-content-sha256"]
        else { return .error(403, "AccessDenied", "The request isn't signed") }
        guard hash == Self.hex(SHA256.hash(data: request.body)) else {
            return .error(400, "XAmzContentSHA256Mismatch", "The body has another hash")
        }
        var fields: [String: String] = [:]
        for part in authorization.dropFirst("AWS4-HMAC-SHA256 ".count).split(separator: ",") {
            let pair = part.trimmingCharacters(in: .whitespaces).split(separator: "=", maxSplits: 1)
            fields[String(pair[0])] = String(pair[1])
        }
        let day = String(time.prefix(8))
        let scope = "\(day)/\(Self.region)/s3/aws4_request"
        guard fields["Credential"] == "\(Self.credentials.accessKeyID)/\(scope)" else {
            return .error(403, "InvalidAccessKeyId", "The access key isn't known")
        }
        let signed = (fields["SignedHeaders"] ?? "").split(separator: ";").map(String.init)
        guard Set(["host", "x-amz-date", "x-amz-content-sha256"]).isSubset(of: signed) else {
            return .error(403, "AccessDenied", "Headers that must be signed aren't")
        }
        let query = request.query.split(separator: "&").sorted().joined(separator: "&")
        let canonical = "\(request.method)\n\(request.path)\n\(query)\n"
            + signed.map { "\($0):\(headers[$0] ?? "")\n" }.joined()
            + "\n\(signed.joined(separator: ";"))\n\(hash)"
        let text = "AWS4-HMAC-SHA256\n\(time)\n\(scope)\n"
            + Self.hex(SHA256.hash(data: Data(canonical.utf8)))
        var key = Data("AWS4\(Self.credentials.secretAccessKey)".utf8)
        for part in [day, Self.region, "s3", "aws4_request", text] {
            key = Data(HMAC<SHA256>.authenticationCode(
                for: Data(part.utf8), using: SymmetricKey(data: key)))
        }
        guard fields["Signature"] == Self.hex(key) else {
            return .error(403, "SignatureDoesNotMatch", "The signature is another")
        }
        let formatter = DateFormatter()
        formatter.locale = Locale(identifier: "en_US_POSIX")
        formatter.timeZone = TimeZone(identifier: "GMT")
        formatter.dateFormat = "yyyyMMdd'T'HHmmss'Z'"
        let now = Date().addingTimeInterval(clockAhead)
        guard let date = formatter.date(from: time), abs(now.timeIntervalSince(date)) < 900 else {
            return .error(
                403, "RequestTimeTooSkewed",
                "The difference between the request time and the current time is too large.")
        }
        return nil
    }

    // MARK: S3

    private func answer(_ request: Request) async -> Response {
        if let refusal = refusal(of: request) { return refusal }
        let parts = request.path.dropFirst().split(
            separator: "/", maxSplits: 1, omittingEmptySubsequences: false)
        guard parts.first.map(String.init) == Self.bucket else {
            return .error(404, "NoSuchBucket", "The specified bucket does not exist")
        }
        let key = parts.count > 1 ? parts[1].removingPercentEncoding! : ""
        do {
            return key.isEmpty
                ? try await listing(request) : try await object(request, key)
        } catch {
            return .error(416, "InvalidRange", "The range can't be satisfied")
        }
    }

    private func object(_ request: Request, _ key: String) async throws -> Response {
        let absent = Response.error(404, "NoSuchKey", "The specified key does not exist.")
        let ifMatch = request.headers["if-match"].map { ETag(rawValue: $0) }
        let ifNoneMatch = request.headers["if-none-match"].map { ETag(rawValue: $0) }
        func headers(_ etag: ETag, _ date: Date) -> [String: String] {
            ["ETag": etag.rawValue, "Last-Modified": Self.httpDate(date)]
        }
        switch request.method {
        case "PUT":
            let condition: WriteCondition =
                ifMatch.map { .unchanged($0) } ?? (ifNoneMatch == nil ? .none : .absent)
            if ifMatch != nil, await objects.object(key) == nil { return absent }
            switch try await objects.put(key, .data(request.body), if: condition) {
            case .written(let etag):
                return Response(status: 200, headers: ["ETag": etag.rawValue])
            case .refused:
                return .error(
                    412, "PreconditionFailed",
                    "At least one of the pre-conditions you specified did not hold")
            }
        case "GET":
            guard let object = try await objects.get(key) else { return absent }
            if let ifMatch, ifMatch != object.etag { return .error(412, "PreconditionFailed") }
            if ifNoneMatch == object.etag {
                return Response(status: 304, headers: ["ETag": object.etag.rawValue])
            }
            var response = Response(
                status: 200, headers: headers(object.etag, object.lastModified),
                body: object.data)
            if let range = request.headers["range"] {
                let ends = range.dropFirst("bytes=".count).split(separator: "-")
                    .compactMap { Int($0) }
                guard ends[0] < object.data.count else { return .error(416, "InvalidRange") }
                // Like S3, up to the end if the range goes on beyond it.
                let last = min(ends[1], object.data.count - 1)
                response.status = 206
                response.body = Data(object.data[ends[0]...last])
                response.headers["Content-Range"] =
                    "bytes \(ends[0])-\(last)/\(object.data.count)"
            }
            return response
        case "HEAD":
            guard let info = try await objects.head(key) else { return Response(status: 404) }
            return Response(
                status: 200,
                headers: headers(info.etag, info.lastModified)
                    .merging(["Content-Length": String(info.size)]) { $1 })
        case "DELETE":
            try await objects.delete(key)
            return Response(status: 204)
        default:
            return .error(405, "MethodNotAllowed")
        }
    }

    private func listing(_ request: Request) async throws -> Response {
        var query: [String: String] = [:]
        for part in request.query.split(separator: "&") {
            let pair = part.split(separator: "=", maxSplits: 1, omittingEmptySubsequences: false)
            query[String(pair[0])] = pair[1].removingPercentEncoding
        }
        guard request.method == "GET", query["list-type"] == "2" else {
            return .error(400, "InvalidRequest")
        }
        let page = try await objects.list(
            prefix: query["prefix"] ?? "", delimiter: query["delimiter"],
            startAfter: query["start-after"],
            // A token that is no key, so that nothing comes to rely on that.
            continuationToken: query["continuation-token"].map {
                String(decoding: Data(base64Encoded: $0)!, as: UTF8.self)
            },
            maxKeys: query["max-keys"].flatMap { Int($0) })
        func escaped(_ text: String) -> String {
            text.replacing("&", with: "&amp;").replacing("<", with: "&lt;")
        }
        let date = Date.ISO8601FormatStyle(includingFractionalSeconds: true)
        var xml = "<?xml version=\"1.0\" encoding=\"UTF-8\"?>\n"
            + "<ListBucketResult xmlns=\"http://s3.amazonaws.com/doc/2006-03-01/\">"
            + "<Name>\(Self.bucket)</Name><Prefix>\(escaped(query["prefix"] ?? ""))</Prefix>"
            + "<IsTruncated>\(page.nextContinuationToken != nil)</IsTruncated>"
        for object in page.objects {
            // S3 gives whole seconds, as in the answers to GET and HEAD.
            let seconds = Date(
                timeIntervalSince1970: object.lastModified.timeIntervalSince1970.rounded(.down))
            xml += "<Contents><Key>\(escaped(object.key))</Key>"
                + "<LastModified>\(seconds.formatted(date))</LastModified>"
                + "<ETag>\(object.etag.rawValue.replacing("\"", with: "&quot;"))</ETag>"
                + "<Size>\(object.size)</Size><StorageClass>STANDARD</StorageClass></Contents>"
        }
        for prefix in page.commonPrefixes {
            xml += "<CommonPrefixes><Prefix>\(escaped(prefix))</Prefix></CommonPrefixes>"
        }
        if let token = page.nextContinuationToken {
            xml += "<NextContinuationToken>\(Data(token.utf8).base64EncodedString())"
                + "</NextContinuationToken>"
        }
        return Response(
            status: 200, headers: ["Content-Type": "application/xml"],
            body: Data((xml + "</ListBucketResult>").utf8))
    }
}
