import CryptoKit
import Foundation
@testable import GraphSync

/// A small S3 service on this machine, for tests. It checks each signature against what
/// arrived, with code of its own, so that it shares no mistake with `SigV4Signer`.
///
/// What it can't show, since it only does what its author expects of S3, is
/// listed in GraphKit's README.
final class LocalS3Server: LocalObjectServer {
    static let credentials = S3Credentials(
        accessKeyID: "TESTKEY", secretAccessKey: "test/secret+key")
    static let region = "auto"

    let objects: InMemoryObjectStore
    let http: LocalHTTPServer

    init(pageSize: Int, clockAhead: TimeInterval, onPart: @escaping LocalHTTPServer.OnPart) async throws {
        let objects = InMemoryObjectStore(pageSize: pageSize)
        self.objects = objects
        http = try await LocalHTTPServer(clockAhead: clockAhead, onPart: onPart) {
            await Service(objects: objects, clockAhead: clockAhead).answer($0)
        }
    }

    func client(bucket: String) -> S3ObjectStore { client(credentials: Self.credentials, bucket: bucket) }

    func client(credentials: S3Credentials, bucket: String = bucket) -> S3ObjectStore {
        S3ObjectStore(
            configuration: S3Configuration(
                endpoint: http.endpoint, bucket: bucket, region: Self.region),
            credentials: credentials, session: .patient())
    }

    static func error(_ status: Int, _ code: String, _ message: String) -> Response {
        Response(
            status: status, headers: ["Content-Type": "application/xml"],
            body: Data("""
                <?xml version="1.0" encoding="UTF-8"?>
                <Error><Code>\(code)</Code><Message>\(message)</Message></Error>
                """.utf8))
    }
}

private struct Service {
    typealias Request = LocalHTTPServer.Request
    typealias Response = LocalHTTPServer.Response

    let objects: InMemoryObjectStore
    let clockAhead: TimeInterval

    private func failure(_ status: Int, _ code: String, _ message: String = "") -> Response {
        LocalS3Server.error(status, code, message)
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
        else { return failure(403, "AccessDenied", "The request isn't signed") }
        guard hash == Self.hex(SHA256.hash(data: request.body)) else {
            return failure(400, "XAmzContentSHA256Mismatch", "The body has another hash")
        }
        var fields: [String: String] = [:]
        for part in authorization.dropFirst("AWS4-HMAC-SHA256 ".count).split(separator: ",") {
            let pair = part.trimmingCharacters(in: .whitespaces).split(separator: "=", maxSplits: 1)
            fields[String(pair[0])] = String(pair[1])
        }
        let day = String(time.prefix(8))
        let scope = "\(day)/\(LocalS3Server.region)/s3/aws4_request"
        guard fields["Credential"] == "\(LocalS3Server.credentials.accessKeyID)/\(scope)" else {
            return failure(403, "InvalidAccessKeyId", "The access key isn't known")
        }
        let signed = (fields["SignedHeaders"] ?? "").split(separator: ";").map(String.init)
        guard Set(["host", "x-amz-date", "x-amz-content-sha256"]).isSubset(of: signed) else {
            return failure(403, "AccessDenied", "Headers that must be signed aren't")
        }
        let query = request.query.split(separator: "&").sorted().joined(separator: "&")
        let canonical = "\(request.method)\n\(request.path)\n\(query)\n"
            + signed.map { "\($0):\(headers[$0] ?? "")\n" }.joined()
            + "\n\(signed.joined(separator: ";"))\n\(hash)"
        let text = "AWS4-HMAC-SHA256\n\(time)\n\(scope)\n"
            + Self.hex(SHA256.hash(data: Data(canonical.utf8)))
        var key = Data("AWS4\(LocalS3Server.credentials.secretAccessKey)".utf8)
        for part in [day, LocalS3Server.region, "s3", "aws4_request", text] {
            key = Data(HMAC<SHA256>.authenticationCode(
                for: Data(part.utf8), using: SymmetricKey(data: key)))
        }
        guard fields["Signature"] == Self.hex(key) else {
            return failure(403, "SignatureDoesNotMatch", "The signature is another")
        }
        let formatter = DateFormatter()
        formatter.locale = Locale(identifier: "en_US_POSIX")
        formatter.timeZone = TimeZone(identifier: "GMT")
        formatter.dateFormat = "yyyyMMdd'T'HHmmss'Z'"
        let now = Date().addingTimeInterval(clockAhead)
        guard let date = formatter.date(from: time), abs(now.timeIntervalSince(date)) < 900 else {
            return failure(
                403, "RequestTimeTooSkewed",
                "The difference between the request time and the current time is too large.")
        }
        return nil
    }

    // MARK: S3

    func answer(_ request: Request) async -> Response {
        if let refusal = refusal(of: request) { return refusal }
        let parts = request.path.dropFirst().split(
            separator: "/", maxSplits: 1, omittingEmptySubsequences: false)
        guard parts.first.map(String.init) == LocalS3Server.bucket else {
            return failure(404, "NoSuchBucket", "The specified bucket does not exist")
        }
        let key = parts.count > 1 ? parts[1].removingPercentEncoding! : ""
        do {
            return key.isEmpty
                ? try await listing(request) : try await object(request, key)
        } catch {
            return failure(416, "InvalidRange", "The range can't be satisfied")
        }
    }

    private func object(_ request: Request, _ key: String) async throws -> Response {
        let absent = failure(404, "NoSuchKey", "The specified key does not exist.")
        let ifMatch = request.headers["if-match"].map { ETag(rawValue: $0) }
        let ifNoneMatch = request.headers["if-none-match"].map { ETag(rawValue: $0) }
        func headers(_ etag: ETag, _ date: Date) -> [String: String] {
            ["ETag": etag.rawValue, "Last-Modified": LocalHTTPServer.httpDate(date)]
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
                return failure(
                    412, "PreconditionFailed",
                    "At least one of the pre-conditions you specified did not hold")
            }
        case "GET":
            guard let object = try await objects.get(key) else { return absent }
            if let ifMatch, ifMatch != object.etag { return failure(412, "PreconditionFailed") }
            if ifNoneMatch == object.etag {
                return Response(status: 304, headers: ["ETag": object.etag.rawValue])
            }
            var response = Response(
                status: 200, headers: headers(object.etag, object.lastModified),
                body: object.data)
            if let range = request.headers["range"] {
                let ends = range.dropFirst("bytes=".count).split(separator: "-")
                    .compactMap { Int($0) }
                guard ends[0] < object.data.count else { return failure(416, "InvalidRange") }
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
            return failure(405, "MethodNotAllowed")
        }
    }

    private func listing(_ request: Request) async throws -> Response {
        let query = LocalS3Server.parameters(request)
        guard request.method == "GET", query["list-type"] == "2" else {
            return failure(400, "InvalidRequest")
        }
        let page = try await objects.list(
            prefix: query["prefix"] ?? "", delimiter: query["delimiter"],
            startAfter: query["start-after"],
            // A token that is no key, so that nothing comes to rely on that.
            continuationToken: query["continuation-token"].map {
                String(decoding: Data(base64Encoded: $0)!, as: UTF8.self)
            },
            maxKeys: query["max-keys"].flatMap { Int($0) })
        let escaped = LocalS3Server.escaped
        let date = Date.ISO8601FormatStyle(includingFractionalSeconds: true)
        var xml = "<?xml version=\"1.0\" encoding=\"UTF-8\"?>\n"
            + "<ListBucketResult xmlns=\"http://s3.amazonaws.com/doc/2006-03-01/\">"
            + "<Name>\(LocalS3Server.bucket)</Name><Prefix>\(escaped(query["prefix"] ?? ""))</Prefix>"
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
