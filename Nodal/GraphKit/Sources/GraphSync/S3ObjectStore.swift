import Foundation

/// Where a graph's objects live.
package struct S3Configuration: Sendable, Equatable {
    /// For example `https://<account>.r2.cloudflarestorage.com`.
    package var endpoint: URL
    package var bucket: String
    /// `auto` for R2.
    package var region: String

    package init(endpoint: URL, bucket: String, region: String) {
        self.endpoint = endpoint
        self.bucket = bucket
        self.region = region
    }
}

/// An `ObjectStore` on an S3-compatible service (Cloudflare R2 is the
/// primary target), with path-style addressing and SigV4 signing.
package struct S3ObjectStore: HTTPObjectStore {
    package let configuration: S3Configuration
    package let transport: HTTPTransport
    private let signer: SigV4Signer

    package init(
        configuration: S3Configuration, credentials: S3Credentials,
        session: URLSession = HTTPTransport.session, now: @escaping @Sendable () -> Date = Date.init
    ) {
        self.configuration = configuration
        self.signer = SigV4Signer(credentials: credentials, region: configuration.region)
        transport = HTTPTransport(session: session, now: now)
    }

    /// The signature covers the body by its hash, not the additional `headers`.
    package func request(
        method: String, key: String, query: [(String, String)], headers: [(String, String)],
        body: Data
    ) -> URLRequest {
        let endpoint = configuration.endpoint
        var request = HTTPTransport.request(
            method: method, endpoint: endpoint, bucket: configuration.bucket, key: key,
            percentEncodedQuery: SigV4Signer.canonicalQuery(query))
        var host = endpoint.host() ?? ""
        if let port = endpoint.port, !(endpoint.scheme == "https" && port == 443),
            !(endpoint.scheme == "http" && port == 80)
        {
            host += ":\(port)"
        }
        let signature = signer.sign(
            .init(
                method: method,
                path: HTTPTransport.path(
                    endpoint: endpoint, bucket: configuration.bucket, key: key),
                query: query, headers: [("host", host)],
                payloadHash: SigV4Signer.sha256Hex(body)),
            date: transport.now())
        for (name, value) in signature.headers + headers {
            request.setValue(value, forHTTPHeaderField: name)
        }
        return request
    }

    package static let writtenStatus = 200

    /// Without a body, in the answer to a HEAD, a missing bucket looks the same.
    package func isAbsent(_ answer: HTTPAnswer) -> Bool {
        answer.status == 404 && answer.errorCode != "NoSuchBucket"
    }

    package func isRefusal(_ answer: HTTPAnswer) -> Bool { answer.status == 412 }

    package func list(
        prefix: String, delimiter: String?, startAfter: String?,
        continuationToken: String?, maxKeys: Int?
    ) async throws -> ListPage {
        var query: [(String, String)] = [("list-type", "2"), ("prefix", prefix)]
        if let delimiter { query.append(("delimiter", delimiter)) }
        if let startAfter { query.append(("start-after", startAfter)) }
        if let continuationToken { query.append(("continuation-token", continuationToken)) }
        if let maxKeys { query.append(("max-keys", String(maxKeys))) }
        let body = try await listing(prefix: prefix, query: query)
        guard let page = ListBucketResultParser.parse(body) else {
            throw ObjectStoreError.invalidResponse("unreadable listing for \(prefix)")
        }
        return page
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
