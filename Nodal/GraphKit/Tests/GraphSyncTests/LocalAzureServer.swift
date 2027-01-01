import CryptoKit
import Foundation
import Synchronization
@testable import GraphSync

/// A small Azure Blob service on this machine, for tests. It answers as Microsoft's
/// documentation says, and where that leaves something open, as `open` says. It checks the
/// signature of each SAS with code of its own.
///
/// https://learn.microsoft.com/en-us/rest/api/storageservices/blob-service-rest-api
///
/// What it can't show, since it only does what its author reads there, is listed in GraphKit's
/// README.
final class LocalAzureServer: LocalObjectServer {
    /// What the documentation doesn't say.
    struct Open: Sendable {
        /// The answer to `If-None-Match: *` for a blob that exists.
        var existing = (412, "ConditionNotMet")
        /// The answer to `If-Match` for one that doesn't.
        var missing = (412, "ConditionNotMet")
    }

    static let accountKey = Data("the key of the account".utf8)
    static let policy = "mac-2026-12"

    let objects: InMemoryObjectStore
    let http: LocalHTTPServer
    let service: Service

    convenience init(
        pageSize: Int, clockAhead: TimeInterval, onPart: @escaping LocalHTTPServer.OnPart
    ) async throws {
        try await self.init(pageSize: pageSize, clockAhead: clockAhead, onPart: onPart, open: Open())
    }

    init(
        pageSize: Int = 1000, clockAhead: TimeInterval = 0,
        onPart: @escaping LocalHTTPServer.OnPart = { _ in }, open: Open, isHierarchical: Bool = false
    ) async throws {
        objects = InMemoryObjectStore(pageSize: pageSize)
        let service = Service(
            objects: objects, pageSize: pageSize, open: open, isHierarchical: isHierarchical)
        self.service = service
        http = try await LocalHTTPServer(clockAhead: clockAhead, onPart: onPart) {
            await service.answer($0)
        }
    }

    func client(bucket: String) -> AzureObjectStore { client(sas: Self.sas(container: bucket), bucket: bucket) }

    func client(sas: String, bucket: String = bucket) -> AzureObjectStore {
        try! AzureObjectStore(
            endpoint: http.endpoint, container: bucket,
            credentials: S3Credentials(accessKeyID: Self.policy, secretAccessKey: sas),
            session: .patient())
    }

    /// The stored access policies of the container, with their rights.
    func setPolicies(_ policies: [String: String]) { service.policies.withLock { $0 = policies } }

    /// A SAS as the portal makes one.
    static func sas(policy: String = policy, container: String = bucket) -> String {
        let signature = signature(policy: policy, container: container, version: "2024-11-04")
        return "si=\(policy)&spr=https&sv=2024-11-04&sr=c&sig="
            + signature.addingPercentEncoding(withAllowedCharacters: .alphanumerics)!
    }

    /// The lines of "Version 2020-12-06 and later".
    /// https://learn.microsoft.com/en-us/rest/api/storageservices/create-service-sas
    static func signature(policy: String, container: String, version: String) -> String {
        let lines = [
            "", "", "", "/blob/local/\(container)", policy, "", "https", version, "c", "", "", "",
            "", "", "", "",
        ]
        let code = HMAC<SHA256>.authenticationCode(
            for: Data(lines.joined(separator: "\n").utf8), using: SymmetricKey(data: accountKey))
        return Data(code).base64EncodedString()
    }

    static func error(_ status: Int, _ code: String, _ message: String) -> Response {
        Response(
            status: status, headers: ["Content-Type": "application/xml", "x-ms-error-code": code],
            body: Data("""
                <?xml version="1.0" encoding="utf-8"?><Error><Code>\(code)</Code><Message>\(message)
                RequestId:42a48a49-201e-0092-3770-a7ea70000000
                Time:2026-12-26T09:04:16.3226200Z</Message></Error>
                """.utf8))
    }

    final class Service: Sendable {
        let objects: InMemoryObjectStore
        let pageSize: Int
        let open: Open
        let isHierarchical: Bool
        let policies = Mutex([LocalAzureServer.policy: "rcwdl"])

        init(objects: InMemoryObjectStore, pageSize: Int, open: Open, isHierarchical: Bool) {
            self.objects = objects
            self.pageSize = pageSize
            self.open = open
            self.isHierarchical = isHierarchical
        }

        private func failure(_ status: Int, _ code: String, _ message: String = "") -> Response {
            LocalAzureServer.error(status, code, message)
        }

        func answer(_ request: Request) async -> Response {
            let query = LocalAzureServer.parameters(request)
            let parts = request.path.dropFirst().split(
                separator: "/", maxSplits: 1, omittingEmptySubsequences: false)
            let container = parts.first.map(String.init) ?? ""
            guard query["sr"] == "c", query["spr"] == "https", let policy = query["si"],
                let rights = policies.withLock({ $0[policy] }),
                query["sig"] == LocalAzureServer.signature(
                    policy: policy, container: container, version: query["sv"] ?? "")
            else {
                var refusal = failure(
                    403, "AuthenticationFailed",
                    "Server failed to authenticate the request. Make sure the value of "
                        + "Authorization header is formed correctly including the signature.")
                let detail = "<AuthenticationErrorDetail>sig=\(query["sig"] ?? "")</AuthenticationErrorDetail>"
                refusal.body = Data(String(decoding: refusal.body, as: UTF8.self)
                    .replacing("</Error>", with: detail + "</Error>").utf8)
                return refusal
            }
            guard let version = query["api-version"], version >= "2023-05-03" else {
                return failure(400, "UnsupportedQueryParameter", "An old version has no startFrom")
            }
            guard request.headers["x-ms-date"].flatMap(HTTPTransport.date) != nil else {
                return failure(400, "MissingRequiredHeader")
            }
            let key = parts.count > 1 ? parts[1].removingPercentEncoding! : ""
            let isListing = key.isEmpty && query["restype"] == "container" && query["comp"] == "list"
            let needed: String = switch request.method {
            case "GET" where isListing: "l"
            case "GET", "HEAD": "r"
            case "PUT": await objects.object(key) == nil ? "cw" : "w"
            case "DELETE": "d"
            default: ""
            }
            guard needed.contains(where: rights.contains) else {
                return failure(
                    403, "AuthorizationPermissionMismatch",
                    "This request is not authorized to perform this operation using this permission.")
            }
            guard container == LocalAzureServer.bucket else {
                return failure(404, "ContainerNotFound", "The specified container does not exist.")
            }
            if isListing { return await listing(query) }
            guard !key.isEmpty else { return failure(400, "InvalidUri") }
            do {
                return try await object(request, key)
            } catch {
                return failure(416, "InvalidRange", "The range specified is invalid")
            }
        }

        private func object(_ request: Request, _ key: String) async throws -> Response {
            let absent = failure(404, "BlobNotFound", "The specified blob does not exist.")
            let ifMatch = request.headers["if-match"].map { ETag(rawValue: $0) }
            let ifNoneMatch = request.headers["if-none-match"].map { ETag(rawValue: $0) }
            if ifMatch != nil, ifNoneMatch != nil {
                return failure(400, "MultipleConditionHeadersNotSupported")
            }
            func headers(_ info: ObjectInfo) -> [String: String] {
                var headers = [
                    "ETag": info.etag.rawValue,
                    "Last-Modified": LocalHTTPServer.httpDate(info.lastModified),
                    "x-ms-blob-type": "BlockBlob",
                ]
                if isHierarchical { headers["x-ms-resource-type"] = "file" }
                return headers
            }
            let info = try await objects.head(key)
            switch request.method {
            case "PUT":
                guard request.headers["x-ms-blob-type"] == "BlockBlob",
                    request.headers["x-ms-version"] != nil
                else { return failure(400, "MissingRequiredHeader") }
                let hash = Data(Insecure.MD5.hash(data: request.body)).base64EncodedString()
                if let given = request.headers["content-md5"], given != hash {
                    return failure(400, "Md5Mismatch")
                }
                if ifMatch != nil, info == nil { return failure(open.missing.0, open.missing.1) }
                let condition: WriteCondition =
                    ifMatch.map { .unchanged($0) } ?? (ifNoneMatch == nil ? .none : .absent)
                switch try await objects.put(key, .data(request.body), if: condition) {
                case .written(let etag):
                    return Response(status: 201, headers: ["ETag": etag.rawValue])
                case .refused:
                    return ifMatch == nil
                        ? failure(open.existing.0, open.existing.1) : failure(412, "ConditionNotMet")
                }
            case "GET", "HEAD":
                guard let info else { return absent }
                if let ifMatch, ifMatch != info.etag { return failure(412, "ConditionNotMet") }
                if ifNoneMatch == info.etag {
                    return Response(status: 304, headers: ["ETag": info.etag.rawValue])
                }
                var response = Response(status: 200, headers: headers(info))
                guard request.method == "GET", let object = try await objects.get(key) else {
                    response.headers["Content-Length"] = String(info.size)
                    return response
                }
                response.body = object.data
                if let range = request.headers["range"] {
                    let ends = range.dropFirst("bytes=".count).split(separator: "-")
                        .compactMap { Int($0) }
                    guard ends[0] < object.data.count else { return failure(416, "InvalidRange") }
                    let last = min(ends[1], object.data.count - 1)
                    response.status = 206
                    response.body = Data(object.data[ends[0]...last])
                }
                return response
            case "DELETE":
                guard info != nil else { return absent }
                try await objects.delete(key)
                return Response(status: 202)
            default:
                return failure(405, "UnsupportedHttpVerb")
            }
        }

        /// A page with the entries from `marker` or `startFrom` on, both inclusive.
        private func listing(_ query: [String: String]) async -> Response {
            let prefix = query["prefix"] ?? ""
            var start = query["startFrom"] ?? ""
            if !start.isEmpty, !start.utf8.starts(with: prefix.utf8) {
                return failure(400, "InvalidQueryParameterValue")
            }
            // A marker that is no name, so that nothing comes to rely on that.
            if let marker = query["marker"] {
                // The documentation doesn't say what both mean together.
                if query["startFrom"] != nil { return failure(400, "InvalidQueryParameterValue") }
                start = String(decoding: Data(base64Encoded: marker)!, as: UTF8.self)
            }
            func less(_ a: String, _ b: String) -> Bool { a.utf8.lexicographicallyPrecedes(b.utf8) }
            let limit = min(query["maxresults"].flatMap { Int($0) } ?? pageSize, pageSize)
            var entries: [String] = []
            var next = ""
            var xml = ""
            let names = await objects.keys.sorted(by: less)
                .filter { $0.utf8.starts(with: prefix.utf8) && !less($0, start) }
            for name in names {
                var entry = name
                if let delimiter = query["delimiter"],
                    let range = name.dropFirst(prefix.count).range(of: delimiter)
                {
                    entry = String(name[..<range.upperBound])
                    if entry == entries.last { continue }
                }
                if entries.count == limit {
                    next = Data(name.utf8).base64EncodedString()
                    break
                }
                entries.append(entry)
                let type = isHierarchical ? "<ResourceType>file</ResourceType>" : ""
                let title = "<Name>\(LocalAzureServer.escaped(entry))</Name>"
                if entry != name {
                    xml += "<BlobPrefix>\(title)</BlobPrefix>"
                } else if let info = try? await objects.head(name) {
                    // The sample in "Enumerating blob resources" has the ETag without quotation marks.
                    xml += "<Blob>\(title)<Properties>"
                        + "<Last-Modified>\(LocalHTTPServer.httpDate(info.lastModified))</Last-Modified>"
                        + "<Etag>\(info.etag.rawValue.replacing("\"", with: ""))</Etag>\(type)"
                        + "<Content-Length>\(info.size)</Content-Length>"
                        + "<BlobType>BlockBlob</BlobType></Properties><OrMetadata /></Blob>"
                }
            }
            return Response(
                status: 200, headers: ["Content-Type": "application/xml"],
                body: Data("""
                    <?xml version="1.0" encoding="utf-8"?>\
                    <EnumerationResults ServiceEndpoint="http://local/" ContainerName="graphs">\
                    <Prefix>\(LocalAzureServer.escaped(prefix))</Prefix><Blobs>\(xml)</Blobs>\
                    <NextMarker>\(next)</NextMarker></EnumerationResults>
                    """.utf8))
        }
    }
}
