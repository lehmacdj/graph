import CryptoKit
import Foundation

/// An `ObjectStore` on Azure Blob Storage, where the bucket is a container. The comments give
/// the pages of Microsoft's documentation that say where it differs from S3.
package struct AzureObjectStore: HTTPObjectStore {
    package let endpoint: URL
    package let container: String
    package let transport: HTTPTransport
    private let sas: AzureSAS

    /// The version of the REST API. With a SAS, the parameter `api-version` names it, and the
    /// version of the SAS would hold otherwise. `startFrom` exists since 2023-05-03, and one
    /// Put Blob can have 5,000 MiB since 2019-12-12.
    /// https://learn.microsoft.com/en-us/rest/api/storageservices/versioning-for-the-azure-storage-services
    static let version = "2023-11-03"

    /// - Parameter credentials: the SAS as the secret.
    package init(
        endpoint: URL, container: String, credentials: S3Credentials,
        session: URLSession = HTTPTransport.session, now: @escaping @Sendable () -> Date = Date.init
    ) throws(AzureSASError) {
        self.endpoint = endpoint
        self.container = container
        sas = try AzureSAS(
            credentials.secretAccessKey, endpoint: endpoint, container: container)
        transport = HTTPTransport(session: session, now: now)
    }

    /// Whether an endpoint is a storage account.
    package static func isAzure(_ endpoint: URL) -> Bool {
        endpoint.host()?.lowercased().hasSuffix(".blob.core.windows.net") ?? false
    }

    package func request(
        method: String, key: String, query: [(String, String)], headers: [(String, String)],
        body: Data
    ) -> URLRequest {
        let query = SigV4Signer.canonicalQuery(query + [("api-version", Self.version)])
        var request = HTTPTransport.request(
            method: method, endpoint: endpoint, bucket: container, key: key,
            percentEncodedQuery: "\(query)&\(sas.query)")
        request.setValue(Self.version, forHTTPHeaderField: "x-ms-version")
        request.setValue(
            HTTPTransport.dateFormatter().string(from: transport.now()),
            forHTTPHeaderField: "x-ms-date")
        if method == "PUT" {
            // https://learn.microsoft.com/en-us/rest/api/storageservices/put-blob
            request.setValue("BlockBlob", forHTTPHeaderField: "x-ms-blob-type")
            // Unlike on S3, the signature doesn't cover the content.
            request.setValue(
                Data(Insecure.MD5.hash(data: body)).base64EncodedString(),
                forHTTPHeaderField: "Content-MD5")
        }
        for (name, value) in headers { request.setValue(value, forHTTPHeaderField: name) }
        return request
    }

    // MARK: Answers

    // https://learn.microsoft.com/en-us/rest/api/storageservices/blob-service-error-codes
    // https://learn.microsoft.com/en-us/rest/api/storageservices/common-rest-api-error-codes

    package static let writtenStatus = 201

    /// Any other 404, such as `ContainerNotFound`, says nothing about the object.
    package func isAbsent(_ answer: HTTPAnswer) -> Bool {
        answer.status == 404 && answer.errorCode == "BlobNotFound"
    }

    /// The status 412 has other reasons too, such as a lease. The documentation doesn't say
    /// whether a write that must create an object fails with 412 or 409, so both count.
    package func isRefusal(_ answer: HTTPAnswer) -> Bool {
        switch (answer.status, answer.errorCode) {
        case (412, "ConditionNotMet"), (412, "TargetConditionNotMet"), (409, "BlobAlreadyExists"):
            true
        default: false
        }
    }

    package func failure(_ answer: HTTPAnswer) -> ObjectStoreError {
        let reason: String? = switch answer.errorCode {
        // There are no codes of their own for these.
        case "AuthenticationFailed":
            "the SAS of the policy \(sas.policy) isn't valid. It has expired, or was revoked, or its "
                + "policy is new and doesn't work yet, which takes up to 30 seconds, or the key of "
                + "the storage account was changed. If this lasts, extend the policy, or make one with a new "
                + "name and a SAS from it, and store that with ge sync set-credentials"
        case "AuthorizationPermissionMismatch":
            "the policy \(sas.policy) doesn't give the right to \(Self.right(for: answer.request)). "
                + "It needs the rights to read, create, write and list"
        case "AuthorizationFailure":
            "the storage account doesn't let this device in, probably because of its network "
                + "settings"
        case let code? where code.hasPrefix("Lease"):
            "somebody has locked this object or its container with a lease in the storage account. "
                + "An administrator has to break the lease there (blob-leased)"
        case "ContainerNotFound":
            "there is no container \(container) in this storage account"
        // The next lines only name the request and the time. A text that could repeat a part of
        // the URL isn't shown: a signature ends with "=", whether that is encoded or not.
        default:
            answer.errorDocument?.message?.split(whereSeparator: \.isNewline).first
                .map(String.init).flatMap { $0.contains(/[=%?]/) ? nil : $0 }
        }
        return .http(
            status: answer.status,
            code: answer.errorCode.flatMap { $0.wholeMatch(of: /[A-Za-z0-9]{1,100}/) == nil ? nil : $0 },
            message: reason, request: answer.request)
    }

    /// What a request needs, by its description.
    private static func right(for request: String) -> String {
        switch request.prefix(while: { $0 != " " }) {
        case "PUT": "create and write objects"
        case "DELETE": "delete objects"
        case "LIST": "list objects"
        default: "read objects"
        }
    }

    // MARK: Hierarchical namespaces

    /// Such a storage account orders names in another way and has directories. Only an account
    /// SAS can ask for that (Get Account Information), but each file shows it.
    /// https://learn.microsoft.com/en-us/rest/api/storageservices/get-blob
    package func check(_ answer: HTTPAnswer) throws {
        if Self.isHierarchical(answer.response.value(forHTTPHeaderField: "x-ms-resource-type")) {
            throw Self.hierarchicalNamespace
        }
    }

    static func isHierarchical(_ resourceType: String?) -> Bool {
        ["file", "directory"].contains(resourceType)
    }

    static let hierarchicalNamespace = ObjectStoreError.unsuitable(
        "the storage account has a hierarchical namespace (Data Lake Storage), which can't be "
            + "turned off. Use a storage account without one (hierarchical-namespace)")

    // MARK: Listings

    /// https://learn.microsoft.com/en-us/rest/api/storageservices/list-blobs
    package func list(
        prefix: String, delimiter: String?, startAfter: String?,
        continuationToken: String?, maxKeys: Int?
    ) async throws -> ListPage {
        func isAfterStart(_ name: String) -> Bool {
            startAfter.map { $0.utf8.lexicographicallyPrecedes(name.utf8) } ?? true
        }
        var query = [("restype", "container"), ("comp", "list"), ("prefix", prefix)]
        if let delimiter { query.append(("delimiter", delimiter)) }
        // The start is a name within the prefix. The documentation doesn't say what it means
        // beside a marker, which is enough for the next page.
        if let continuationToken {
            query.append(("marker", continuationToken))
        } else if let startAfter, !isAfterStart(prefix) {
            guard startAfter.utf8.starts(with: prefix.utf8) else {
                return ListPage(objects: [], commonPrefixes: [], nextContinuationToken: nil)
            }
            query.append(("startFrom", startAfter))
        }
        if let maxKeys { query.append(("maxresults", String(maxKeys))) }
        let body = try await listing(prefix: prefix, query: query)
        guard let (page, isHierarchical) = EnumerationResultsParser.parse(body),
            // Otherwise it answers another request, and the same marker again would never end.
            delimiter != nil || page.commonPrefixes.isEmpty,
            (page.objects.map(\.key) + page.commonPrefixes).allSatisfy({
                $0.utf8.starts(with: prefix.utf8)
            }),
            continuationToken == nil || page.nextContinuationToken != continuationToken
        else {
            throw ObjectStoreError.invalidResponse("unreadable listing for \(prefix)")
        }
        if isHierarchical { throw Self.hierarchicalNamespace }
        // Unlike S3's start-after, startFrom includes its own name.
        return ListPage(
            objects: page.objects.filter { !$0.key.utf8.elementsEqual((startAfter ?? "").utf8) },
            commonPrefixes: page.commonPrefixes.filter(isAfterStart),
            nextContinuationToken: page.nextContinuationToken)
    }
}

/// Parses the `EnumerationResults` of List Blobs.
enum EnumerationResultsParser {
    /// Nil for anything that isn't surely a page of a listing, as in `ListBucketResultParser`.
    static func parse(_ data: Data) -> (ListPage, isHierarchical: Bool)? {
        let delegate = Delegate()
        let parser = XMLParser(data: data)
        parser.shouldProcessNamespaces = true
        parser.delegate = delegate
        // An empty NextMarker ends the listing. A page can have few entries, or none, before that.
        guard parser.parse(), !delegate.unreadable, delegate.collections == 1,
            delegate.markers.count == 1, let marker = delegate.markers.first
        else { return nil }
        let page = ListPage(
            objects: delegate.objects, commonPrefixes: delegate.prefixes,
            nextContinuationToken: marker.isEmpty ? nil : marker)
        return (page, delegate.isHierarchical)
    }

    private final class Delegate: NSObject, XMLParserDelegate {
        var objects: [ObjectInfo] = []
        var prefixes: [String] = []
        /// One of each in a listing, and none in a document with another root.
        var markers: [String] = []
        var collections = 0
        var isHierarchical = false
        /// Whether an entry lacks something that every listing gives.
        var unreadable = false
        private let dates = HTTPTransport.dateFormatter()
        private var path: [String] = []
        private var text = ""
        private var isEncoded = false
        private var name: String?
        private var size: Int64?
        private var etag: ETag?
        private var lastModified: Date?

        func parser(
            _ parser: XMLParser, didStartElement element: String, namespaceURI: String?,
            qualifiedName: String?, attributes: [String: String] = [:]
        ) {
            path.append(element)
            text = ""
            if element == "Blob" || element == "BlobPrefix" {
                (name, size, etag, lastModified) = (nil, nil, nil, nil)
            }
            // A name with characters that XML can't have.
            if element == "Name" { isEncoded = attributes["Encoded"] == "true" }
        }

        func parser(_ parser: XMLParser, foundCharacters string: String) { text += string }

        func parser(
            _ parser: XMLParser, didEndElement element: String, namespaceURI: String?,
            qualifiedName: String?
        ) {
            let entry = "EnumerationResults/Blobs/"
            switch path.joined(separator: "/") {
            case entry + "Blob/Name", entry + "BlobPrefix/Name":
                name = isEncoded ? text.removingPercentEncoding : text
            case entry + "Blob/Properties/Content-Length": size = Int64(text)
            case entry + "Blob/Properties/Last-Modified": lastModified = dates.date(from: text)
            case entry + "Blob/Properties/Etag":
                // A header has the quotation marks, and the sample of a listing has none:
                // https://learn.microsoft.com/en-us/rest/api/storageservices/enumerating-blob-resources
                if !text.isEmpty { etag = ETag(rawValue: text.hasSuffix("\"") ? text : "\"\(text)\"") }
            case entry + "Blob/Properties/ResourceType", entry + "BlobPrefix/Properties/ResourceType":
                if AzureObjectStore.isHierarchical(text) { isHierarchical = true }
            case entry + "Blob":
                if let name, let size, let etag, let lastModified, !name.isEmpty {
                    objects.append(ObjectInfo(
                        key: name, size: size, etag: etag, lastModified: lastModified))
                } else {
                    unreadable = true
                }
            case entry + "BlobPrefix":
                if let name, !name.isEmpty { prefixes.append(name) } else { unreadable = true }
            case "EnumerationResults/Blobs": collections += 1
            case "EnumerationResults/NextMarker": markers.append(text)
            default: break
            }
            path.removeLast()
        }
    }
}
