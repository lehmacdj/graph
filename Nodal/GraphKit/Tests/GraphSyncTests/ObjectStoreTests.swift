import Foundation
import GraphStore
@testable import GraphSync
import Synchronization
import Testing

@Suite struct InMemoryObjectStoreTests {
    @Test func listingSemantics() async throws {
        let store = InMemoryObjectStore(pageSize: 2)
        for key in ["p/a/1", "p/a/2", "p/b/1", "p/c", "p/d/x/y", "q/z"] {
            try await store.put(key, data: Data(key.utf8))
        }
        let delimited = try await store.listAll(prefix: "p/", delimiter: "/")
        #expect(delimited.commonPrefixes == ["p/a/", "p/b/", "p/d/"])
        #expect(delimited.objects.map(\.key) == ["p/c"])
        let after = try await store.listAll(prefix: "p/", startAfter: "p/a/2")
        #expect(after.objects.map(\.key) == ["p/b/1", "p/c", "p/d/x/y"])
        let first = try await store.list(
            prefix: "p/", delimiter: nil, startAfter: nil, continuationToken: nil, maxKeys: nil)
        #expect(first.objects.count == 2)
        #expect(first.nextContinuationToken != nil)
        #expect(try await store.head("p/c") == ObjectInfo(key: "p/c", size: 3))
        #expect(try await store.head("nope") == nil)
        await #expect(throws: ObjectStoreError.notFound(key: "nope")) {
            _ = try await store.get("nope")
        }
    }
}

@Suite struct S3XMLTests {
    @Test func listBucketResult() throws {
        let xml = """
            <?xml version="1.0" encoding="UTF-8"?>
            <ListBucketResult xmlns="http://s3.amazonaws.com/doc/2006-03-01/">
              <Name>bucket</Name><Prefix>g/ops/v1/</Prefix><KeyCount>3</KeyCount>
              <MaxKeys>1000</MaxKeys><Delimiter>/</Delimiter><IsTruncated>true</IsTruncated>
              <NextContinuationToken>tok/en=</NextContinuationToken>
              <Contents><Key>g/ops/v1/x</Key><Size>12</Size><ETag>"e"</ETag></Contents>
              <CommonPrefixes><Prefix>g/ops/v1/aa/</Prefix></CommonPrefixes>
              <CommonPrefixes><Prefix>g/ops/v1/bb/</Prefix></CommonPrefixes>
            </ListBucketResult>
            """
        let page = try #require(ListBucketResultParser.parse(Data(xml.utf8)))
        #expect(page.objects == [ObjectInfo(key: "g/ops/v1/x", size: 12)])
        #expect(page.commonPrefixes == ["g/ops/v1/aa/", "g/ops/v1/bb/"])
        #expect(page.nextContinuationToken == "tok/en=")
    }

    @Test func errorDocument() {
        let xml = """
            <?xml version="1.0" encoding="UTF-8"?>
            <Error><Code>SignatureDoesNotMatch</Code><Message>The request signature \
            we calculated does not match</Message></Error>
            """
        let document = S3ErrorDocument.parse(Data(xml.utf8))
        #expect(document?.code == "SignatureDoesNotMatch")
        let error = ObjectStoreError.http(
            status: 403, code: document?.code, message: document?.message, request: "PUT k")
        #expect(error.description
            == "Object storage refused PUT k: The request signature we calculated does not "
                + "match (HTTP 403, SignatureDoesNotMatch)")
    }
}

/// Answers S3 requests from a test, recording them.
final class StubURLProtocol: URLProtocol, @unchecked Sendable {
    typealias Handler = @Sendable (URLRequest) -> (status: Int, body: Data)
    static let handler = Mutex<Handler?>(nil)
    static let requests = Mutex<[URLRequest]>([])

    override class func canInit(with request: URLRequest) -> Bool { true }
    override class func canonicalRequest(for request: URLRequest) -> URLRequest { request }

    override func startLoading() {
        Self.requests.withLock { $0.append(request) }
        let (status, body) = Self.handler.withLock { $0 }!(request)
        let response = HTTPURLResponse(
            url: request.url!, statusCode: status, httpVersion: "HTTP/1.1",
            headerFields: ["Content-Length": String(body.count)])!
        client?.urlProtocol(self, didReceive: response, cacheStoragePolicy: .notAllowed)
        client?.urlProtocol(self, didLoad: body)
        client?.urlProtocolDidFinishLoading(self)
    }

    override func stopLoading() {}
}

@Suite struct S3ObjectStoreTests {
    @Test func requestsAndResponses() async throws {
        let configuration = URLSessionConfiguration.ephemeral
        configuration.protocolClasses = [StubURLProtocol.self]
        let s3 = S3ObjectStore(
            configuration: S3Configuration(
                endpoint: URL(string: "https://acct.r2.cloudflarestorage.com")!,
                bucket: "graphs", region: "auto"),
            credentials: S3Credentials(accessKeyID: "AKID", secretAccessKey: "secret"),
            session: URLSession(configuration: configuration),
            now: { Date(timeIntervalSince1970: 1_760_000_000) })
        StubURLProtocol.handler.withLock {
            $0 = { request in
                switch (request.httpMethod!, request.url!.path) {
                case ("PUT", _): return (200, Data())
                case ("GET", "/graphs/p/missing"):
                    return (404, Data("<Error><Code>NoSuchKey</Code></Error>".utf8))
                case ("GET", "/graphs/p/denied"):
                    return (403, Data(
                        "<Error><Code>AccessDenied</Code><Message>Access Denied</Message></Error>"
                            .utf8))
                case ("GET", "/graphs/p/k"): return (200, Data("content".utf8))
                case ("HEAD", "/graphs/p/k"): return (200, Data("content".utf8))
                case ("HEAD", _): return (404, Data())
                case ("GET", "/graphs"):
                    return (200, Data("""
                        <ListBucketResult><IsTruncated>false</IsTruncated>
                        <Contents><Key>p/k</Key><Size>7</Size></Contents>
                        </ListBucketResult>
                        """.utf8))
                default: return (500, Data())
                }
            }
        }
        try await s3.put("p/k", data: Data("content".utf8))
        #expect(try await s3.get("p/k") == Data("content".utf8))
        #expect(try await s3.head("p/k")?.key == "p/k")
        #expect(try await s3.head("p/none") == nil)
        await #expect(throws: ObjectStoreError.notFound(key: "p/missing")) {
            _ = try await s3.get("p/missing")
        }
        await #expect(throws: ObjectStoreError.http(
            status: 403, code: "AccessDenied", message: "Access Denied", request: "GET p/denied")) {
            _ = try await s3.get("p/denied")
        }
        let page = try await s3.list(
            prefix: "p/", delimiter: "/", startAfter: "p/a b", continuationToken: nil,
            maxKeys: nil)
        #expect(page.objects == [ObjectInfo(key: "p/k", size: 7)])

        let requests = StubURLProtocol.requests.withLock { $0 }
        let put = try #require(requests.first)
        #expect(put.url?.absoluteString == "https://acct.r2.cloudflarestorage.com/graphs/p/k")
        #expect(put.value(forHTTPHeaderField: "X-Amz-Content-Sha256")
            == SigV4Signer.sha256Hex(Data("content".utf8)))
        let authorization = try #require(put.value(forHTTPHeaderField: "Authorization"))
        #expect(authorization.hasPrefix(
            "AWS4-HMAC-SHA256 Credential=AKID/20251009/auto/s3/aws4_request, "
                + "SignedHeaders=host;x-amz-content-sha256;x-amz-date, Signature="))
        let list = try #require(requests.last)
        #expect(list.url?.query(percentEncoded: true)
            == "delimiter=%2F&list-type=2&prefix=p%2F&start-after=p%2Fa%20b")
    }
}
