import Foundation
import GraphStore
@testable import GraphSync
import Synchronization
import Testing

@Suite(.removingGraphs) struct InMemoryObjectStoreTests {
    @Test func listingSemantics() async throws {
        let store = InMemoryObjectStore(pageSize: 2)
        for key in ["p/a/1", "p/a/2", "p/b/1", "p/c", "p/d/x/y", "q/z"] {
            try await store.put(key, .data(Data(key.utf8)))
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
    }

    @Test func lostResponsesAndFailuresBeforeTheWrite() async throws {
        let store = InMemoryObjectStore()
        await store.inject(.init(.put, afterApplying: true))
        await store.inject(.init(.put))
        for _ in 0..<2 {
            do {
                _ = try await store.put("k", .data(Data("one".utf8)), if: .absent)
                Issue.record("the injected failure was not thrown")
            } catch let error as ObjectStoreError {
                #expect(error.mayHaveWritten)
            }
        }
        #expect(await store.object("k") == Data("one".utf8))
        #expect(try await store.put("k", .data(Data()), if: .absent) == .refused)
    }
}

/// What every store does alike. Those of services run against servers on this machine.
@Suite(.removingGraphs) struct ObjectStoreSemanticsTests {
    enum Kind: CaseIterable { case memory, files, s3, azure }

    /// Runs a test on a new store of this kind.
    func with(_ kind: Kind, _ test: (any ObjectStore) async throws -> Void) async throws {
        switch kind {
        case .memory: try await test(InMemoryObjectStore())
        case .files:
            let store = FileSystemObjectStore(directory: temporaryGraphDirectory("bucket"))
            try await store.create()
            try await test(store)
        case .s3:
            let server = try await LocalS3Server()
            try await test(server.client())
            withExtendedLifetime(server) {}
        case .azure:
            let server = try await LocalAzureServer()
            try await test(server.client())
            withExtendedLifetime(server) {}
        }
    }

    @Test(arguments: Kind.allCases) func reads(kind: Kind) async throws {
        try await with(kind) { store in
            #expect(try await store.head("k") == nil)
            #expect(try await store.get("k") == nil)
            #expect(try await store.get("k", unless: ETag(rawValue: "x")) == .absent)
            #expect(try await store.get("k", range: 0..<1, of: ETag(rawValue: "x")) == .absent)

            let before = Date()
            let etag = try await store.put("k", .data(Data("content".utf8)))
            let object = try #require(try await store.get("k"))
            #expect(object.data == Data("content".utf8))
            #expect(object.etag == etag)
            #expect(abs(object.lastModified.timeIntervalSince(before)) < 60)
            #expect(try await store.get("k", unless: etag) == .unchanged)
            #expect(try await store.get("k", unless: ETag(rawValue: "x")) == .object(object))
            let info = ObjectInfo(
                key: "k", size: 7, etag: etag, lastModified: object.lastModified)
            #expect(try await store.head("k") == info)
            #expect(try await store.listAll(prefix: "").objects == [info])

            #expect(try await store.get("k", range: 2..<5, of: etag)
                == .bytes(Data("nte".utf8)))
            #expect(try await store.get("k", range: 0..<7, of: etag) == .bytes(object.data))
            await #expect(throws: ObjectStoreError.self) {
                try await store.get("k", range: 5..<8, of: etag)
            }
            let later = try await store.put("k", .data(Data("content".utf8)))
            #expect(later != etag)
            #expect(try await store.get("k", range: 2..<5, of: etag) == .changed)
        }
    }

    @Test(arguments: Kind.allCases) func conditionalWrites(kind: Kind) async throws {
        try await with(kind) { store in
            let missing = ETag(rawValue: "x")
            #expect(try await store.put("k", .data(Data("0".utf8)), if: .unchanged(missing))
                == .refused)
            #expect(try await store.get("k") == nil)

            guard case .written(let first) = try await store.put(
                "k", .data(Data("1".utf8)), if: .absent)
            else { return #expect(Bool(false), "a create was refused") }
            #expect(try await store.put("k", .data(Data("2".utf8)), if: .absent) == .refused)
            guard case .written(let second) = try await store.put(
                "k", .data(Data("3".utf8)), if: .unchanged(first))
            else { return #expect(Bool(false), "a replacement was refused") }
            #expect(try await store.put("k", .data(Data("4".utf8)), if: .unchanged(first))
                == .refused)
            #expect(try await store.get("k")?.data == Data("3".utf8))

            try await store.delete("k")
            try await store.delete("k")
            #expect(try await store.put("k", .data(Data("5".utf8)), if: .unchanged(second))
                == .refused)
            #expect(try await store.get("k") == nil)
        }
    }

    /// Of writers that all read the same version, one gets through each time.
    @Test(arguments: Kind.allCases) func racingWriters(kind: Kind) async throws {
        try await with(kind) { store in
            @Sendable func addOne() async throws {
                while true {
                    let current = try await store.get("n")
                    let count = current.flatMap { Int(String(decoding: $0.data, as: UTF8.self)) }
                    let result = try await store.put(
                        "n", .data(Data(String((count ?? 0) + 1).utf8)),
                        if: current.map { .unchanged($0.etag) } ?? .absent)
                    if result != .refused { return }
                }
            }
            try await withThrowingTaskGroup(of: Void.self) { group in
                for _ in 0..<8 {
                    group.addTask { for _ in 0..<5 { try await addOne() } }
                }
                try await group.waitForAll()
            }
            #expect(try await store.get("n")?.data == Data("40".utf8))
        }
    }

    @Test(arguments: Kind.allCases) func contentOfAFile(kind: Kind) async throws {
        try await with(kind) { store in
            let url = temporaryGraphDirectory("content")
            try FileManager.default.createDirectory(
                at: url.deletingLastPathComponent(), withIntermediateDirectories: true)
            try Data("from a file".utf8).write(to: url)
            try await store.put("k", .file(url))
            #expect(try await store.get("k")?.data == Data("from a file".utf8))
        }
    }
}

@Suite(.removingGraphs) struct S3XMLTests {
    @Test func listBucketResult() throws {
        let xml = """
            <?xml version="1.0" encoding="UTF-8"?>
            <ListBucketResult xmlns="http://s3.amazonaws.com/doc/2006-03-01/">
              <Name>bucket</Name><Prefix>g/ops/v1/</Prefix><KeyCount>3</KeyCount>
              <MaxKeys>1000</MaxKeys><Delimiter>/</Delimiter><IsTruncated>true</IsTruncated>
              <NextContinuationToken>tok/en=</NextContinuationToken>
              <Contents><Key>g/ops/v1/x</Key><LastModified>2026-10-21T07:00:00.250Z</LastModified>
              <ETag>&quot;e&quot;</ETag><Size>12</Size></Contents>
              <CommonPrefixes><Prefix>g/ops/v1/aa/</Prefix></CommonPrefixes>
              <CommonPrefixes><Prefix>g/ops/v1/bb/</Prefix></CommonPrefixes>
            </ListBucketResult>
            """
        let page = try #require(ListBucketResultParser.parse(Data(xml.utf8)))
        #expect(page.objects == [ObjectInfo(
            key: "g/ops/v1/x", size: 12, etag: ETag(rawValue: "\"e\""),
            lastModified: Date(timeIntervalSince1970: 1_792_566_000.25))])
        #expect(page.commonPrefixes == ["g/ops/v1/aa/", "g/ops/v1/bb/"])
        #expect(page.nextContinuationToken == "tok/en=")
    }

    @Test func listingsThatLackSomething() {
        for body in [
            "<Contents><Key>k</Key><Size>1</Size><ETag>e</ETag></Contents>",
            "<Contents><Key>k</Key><Size>1</Size>"
                + "<LastModified>2026-10-21T07:00:00Z</LastModified></Contents>",
            "<IsTruncated>true</IsTruncated>", "", "<IsTruncated/>",
            "<Contents><IsTruncated>false</IsTruncated></Contents>",
        ] {
            let end = body.contains("IsTruncated") || body.isEmpty
                ? "" : "<IsTruncated>false</IsTruncated>"
            let xml = "<ListBucketResult>\(body)\(end)</ListBucketResult>"
            #expect(ListBucketResultParser.parse(Data(xml.utf8)) == nil)
        }
    }

    /// An endpoint may use any prefix for the namespace.
    @Test func listingWithANamespacePrefix() throws {
        let xml = """
            <s:ListBucketResult xmlns:s="http://s3.amazonaws.com/doc/2006-03-01/">
              <s:Contents><s:Key>k</s:Key><s:Size>1</s:Size><s:ETag>e</s:ETag>
                <s:LastModified>2026-10-21T07:00:00Z</s:LastModified></s:Contents>
              <s:CommonPrefixes><s:Prefix>a/</s:Prefix></s:CommonPrefixes>
              <s:IsTruncated>false</s:IsTruncated>
            </s:ListBucketResult>
            """
        let page = try #require(ListBucketResultParser.parse(Data(xml.utf8)))
        #expect(page.objects.map(\.key) == ["k"])
        #expect(page.commonPrefixes == ["a/"])
    }

    /// Never an empty listing, whatever the status of the answer.
    @Test(arguments: [
        "<Error><Code>InternalError</Code><IsTruncated>false</IsTruncated></Error>",
        "<html><body/></html>",
        "<a><ListBucketResult><IsTruncated>false</IsTruncated></ListBucketResult></a>",
    ]) func answersThatAreNoListing(xml: String) {
        #expect(ListBucketResultParser.parse(Data(xml.utf8)) == nil)
    }

    @Test func errorDocument() {
        let xml = """
            <?xml version="1.0" encoding="UTF-8"?>
            <Error><Code>SignatureDoesNotMatch</Code><Message>The request signature \
            we calculated does not match</Message></Error>
            """
        let document = ErrorDocument.parse(Data(xml.utf8))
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
    struct Answer {
        var status: Int
        var headers: [String: String] = [:]
        var body = Data()

        init(_ status: Int, _ headers: [String: String] = [:], _ body: String = "") {
            self.status = status
            self.headers = headers
            self.body = Data(body.utf8)
        }
    }
    typealias Handler = @Sendable (URLRequest) -> Answer
    static let handler = Mutex<Handler?>(nil)
    static let requests = Mutex<[URLRequest]>([])

    override class func canInit(with request: URLRequest) -> Bool { true }
    override class func canonicalRequest(for request: URLRequest) -> URLRequest { request }

    override func startLoading() {
        Self.requests.withLock { $0.append(request) }
        let answer = Self.handler.withLock { $0 }!(request)
        let response = HTTPURLResponse(
            url: request.url!, statusCode: answer.status, httpVersion: "HTTP/1.1",
            headerFields: ["Content-Length": String(answer.body.count)]
                .merging(answer.headers) { $1 })!
        client?.urlProtocol(self, didReceive: response, cacheStoragePolicy: .notAllowed)
        client?.urlProtocol(self, didLoad: answer.body)
        client?.urlProtocolDidFinishLoading(self)
    }

    override func stopLoading() {}
}

/// Serialized, since the tests share the stub's handler.
@Suite(.serialized, .removingGraphs) struct S3ObjectStoreTests {
    static let etag = ETag(rawValue: "\"e1\"")
    static let headers = ["ETag": "\"e1\"", "Last-Modified": "Wed, 21 Oct 2026 07:00:00 GMT"]
    static let modified = Date(timeIntervalSince1970: 1_792_566_000)

    func store(
        now: @escaping @Sendable () -> Date = { Date(timeIntervalSince1970: 1_760_000_000) },
        _ handler: @escaping StubURLProtocol.Handler
    ) -> S3ObjectStore {
        let configuration = URLSessionConfiguration.ephemeral
        configuration.protocolClasses = [StubURLProtocol.self]
        StubURLProtocol.handler.withLock { $0 = handler }
        StubURLProtocol.requests.withLock { $0 = [] }
        return S3ObjectStore(
            configuration: S3Configuration(
                endpoint: URL(string: "https://acct.r2.cloudflarestorage.com")!,
                bucket: "graphs", region: "auto"),
            credentials: S3Credentials(accessKeyID: "AKID", secretAccessKey: "secret"),
            session: URLSession(configuration: configuration), now: now)
    }

    var requests: [URLRequest] { StubURLProtocol.requests.withLock { $0 } }

    enum Endless: CaseIterable { case sameToken, twoTokens, emptyPages }

    /// A listing that would never end fails. Until then the engine sends no edits.
    @Test(arguments: Endless.allCases) func endlessListing(kind: Endless) async throws {
        let count = Mutex(0)
        let s3 = store { _ in
            let page = count.withLock { $0 += 1; return $0 }
            // So that the test ends without the check too.
            if page > 2_000 { return .init(500) }
            let token = switch kind {
            case .sameToken: 0
            case .twoTokens: page % 2
            case .emptyPages: page
            }
            let object = """
                <Contents><Key>p/k</Key><Size>7</Size><ETag>"e1"</ETag>
                <LastModified>2026-10-21T07:00:00.000Z</LastModified></Contents>
                """
            return .init(200, [:], """
                <ListBucketResult><IsTruncated>true</IsTruncated>
                <NextContinuationToken>\(token)</NextContinuationToken>
                \(kind == .emptyPages ? "" : object)</ListBucketResult>
                """)
        }
        let error = ObjectStoreError.invalidResponse(
            "the listing for p/ seems to have no end, since its pages repeat or stay empty "
                + "(endless-listing)")
        await #expect(throws: error) { try await s3.forEachPage(prefix: "p/") { _ in } }
        let expected = switch kind {
        case .sameToken: 2
        case .twoTokens: 3
        case .emptyPages: ListingProgress.mostEmptyPages
        }
        #expect(requests.count == expected)
    }

    /// The only object comes after many that the listing counts and doesn't show, such as
    /// older versions of it.
    @Test func firstPageAfterManyHiddenObjects() async throws {
        let hidden = 2_500
        let s3 = store { request in
            let query = URLComponents(url: request.url!, resolvingAgainstBaseURL: false)!
                .queryItems!
            func number(_ name: String) -> Int? {
                query.first { $0.name == name }?.value.flatMap { Int($0) }
            }
            let start = number("continuation-token") ?? 0
            let end = min(start + (number("max-keys") ?? 1_000), hidden + 1)
            let object = """
                <Contents><Key>p/k</Key><Size>7</Size><ETag>"e1"</ETag>
                <LastModified>2026-10-21T07:00:00.000Z</LastModified></Contents>
                """
            return .init(200, [:], """
                <ListBucketResult><IsTruncated>\(end <= hidden)</IsTruncated>
                \(end <= hidden ? "<NextContinuationToken>\(end)</NextContinuationToken>" : object)
                </ListBucketResult>
                """)
        }
        let page = try await s3.firstPage(prefix: "p/", maxKeys: 1)
        #expect(page.objects.map(\.key) == ["p/k"])
        #expect(requests.count == 4)
    }

    /// The time that a request takes, before the service says its time or after it, doesn't count.
    @Test(arguments: [
        (after: 0, ahead: 0), (after: 40, ahead: 0), (after: 100, ahead: 0),
        (after: 40, ahead: 600), (after: 40, ahead: -600),
    ]) func clockOffsetOfASlowRequest(after: Int, ahead: Int) async throws {
        let start = 1_760_000_000, time = Shared(start)
        let s3 = store(now: { Date(timeIntervalSince1970: Double(time.value)) }) { _ in
            time.change { $0 += 100 }
            let date = Date(timeIntervalSince1970: Double(start + after - ahead))
            return .init(200, Self.headers.merging(["Date": LocalHTTPServer.httpDate(date)]) { $1 })
        }
        _ = try await s3.get("k")
        let expected = ahead > 0 ? ahead - after : ahead < 0 ? ahead + 100 - after : 0
        #expect(await s3.clockOffset() == Int64(expected * 1_000))
    }

    /// A request that is longer than the offset can't tell it, and says nothing against it. One
    /// that can does.
    @Test(arguments: [600.0, -600]) func clockOffsetAfterASlowRequest(ahead: Double) async throws {
        // The header leaves out the fraction of a second.
        let time = Shared(1_760_000_000.9), duration = Shared(0.0), ahead = Shared(ahead)
        let s3 = store(now: { Date(timeIntervalSince1970: time.value) }) { _ in
            let start = time.value
            time.change { $0 += duration.value }
            // An upload is answered at its end, and a download at its beginning.
            let date = Date(
                timeIntervalSince1970: (ahead.value > 0 ? time.value : start) - ahead.value)
            return .init(200, Self.headers.merging(["Date": LocalHTTPServer.httpDate(date)]) { $1 })
        }
        _ = try await s3.get("k")
        let first = try #require(await s3.clockOffset())
        #expect(abs(first - Int64(ahead.value * 1_000)) < 1_000)
        duration.change { $0 = 1_000.2 }
        _ = try await s3.get("k")
        #expect(await s3.clockOffset() == first)
        duration.change { $0 = 0 }
        ahead.change { $0 = 0 }
        _ = try await s3.get("k")
        #expect(abs(try #require(await s3.clockOffset())) < 1_000)
    }

    /// Also if the first request after that is slow.
    @Test(arguments: [600.0, -600]) func clockThatWasCorrected(last: Double) {
        let start = Date(timeIntervalSince1970: 1_760_000_000)
        #expect(HTTPTransport.offset(of: start + 40, from: start, to: start + 100, last: last) == 0)
    }

    @Test func aSilentRequestEnds() {
        #expect(HTTPTransport.session.configuration.timeoutIntervalForRequest == 60)
    }

    @Test func requestsAndResponses() async throws {
        let s3 = store { request in
            switch (request.httpMethod!, request.url!.path) {
            case ("PUT", _): return .init(200, ["ETag": "\"e1\""])
            case ("GET", "/graphs/p/missing"):
                return .init(404, [:], "<Error><Code>NoSuchKey</Code></Error>")
            case ("GET", "/graphs/p/denied"):
                return .init(403, [:],
                    "<Error><Code>AccessDenied</Code><Message>Access Denied</Message></Error>")
            case ("GET", "/graphs/p/bucket"):
                return .init(404, [:], "<Error><Code>NoSuchBucket</Code></Error>")
            case ("GET", "/graphs/p/k"), ("HEAD", "/graphs/p/k"):
                return .init(200, Self.headers, "content")
            case ("HEAD", _): return .init(404)
            case ("GET", "/graphs"):
                return .init(200, [:], """
                    <ListBucketResult><IsTruncated>false</IsTruncated>
                    <Contents><Key>p/k</Key><Size>7</Size><ETag>"e1"</ETag>
                    <LastModified>2026-10-21T07:00:00.000Z</LastModified></Contents>
                    </ListBucketResult>
                    """)
            default: return .init(500)
            }
        }
        let info = ObjectInfo(
            key: "p/k", size: 7, etag: Self.etag, lastModified: Self.modified)
        #expect(try await s3.put("p/k", .data(Data("content".utf8))) == Self.etag)
        #expect(try await s3.get("p/k") == StoredObject(
            data: Data("content".utf8), etag: Self.etag, lastModified: Self.modified))
        #expect(try await s3.head("p/k") == info)
        #expect(try await s3.head("p/none") == nil)
        #expect(try await s3.get("p/missing") == nil)
        await #expect(throws: ObjectStoreError.http(
            status: 403, code: "AccessDenied", message: "Access Denied", request: "GET p/denied")) {
            _ = try await s3.get("p/denied")
        }
        // A missing bucket says nothing about its objects.
        await #expect(throws: ObjectStoreError.self) { _ = try await s3.get("p/bucket") }
        let page = try await s3.list(
            prefix: "p/", delimiter: "/", startAfter: "p/a b", continuationToken: nil,
            maxKeys: nil)
        #expect(page.objects == [info])

        let put = try #require(requests.first)
        #expect(put.url?.absoluteString == "https://acct.r2.cloudflarestorage.com/graphs/p/k")
        #expect(put.value(forHTTPHeaderField: "X-Amz-Content-Sha256")
            == SigV4Signer.sha256Hex(Data("content".utf8)))
        #expect(put.value(forHTTPHeaderField: "If-Match") == nil)
        #expect(put.value(forHTTPHeaderField: "If-None-Match") == nil)
        let authorization = try #require(put.value(forHTTPHeaderField: "Authorization"))
        #expect(authorization.hasPrefix(
            "AWS4-HMAC-SHA256 Credential=AKID/20251009/auto/s3/aws4_request, "
                + "SignedHeaders=host;x-amz-content-sha256;x-amz-date, Signature="))
        let list = try #require(requests.last)
        #expect(list.url?.query(percentEncoded: true)
            == "delimiter=%2F&list-type=2&prefix=p%2F&start-after=p%2Fa%20b")
    }

    @Test func conditionalRequests() async throws {
        let s3 = store { request in
            if request.value(forHTTPHeaderField: "If-Match") == "\"e1\"" {
                return request.httpMethod == "GET"
                    ? .init(206, Self.headers, "nte") : .init(200, ["ETag": "\"e2\""])
            }
            if request.value(forHTTPHeaderField: "If-Match") == "\"gone\"" {
                return .init(404, [:], "<Error><Code>NoSuchKey</Code></Error>")
            }
            if request.value(forHTTPHeaderField: "If-None-Match") == "\"e1\"" {
                return .init(304)
            }
            return .init(412, [:], "<Error><Code>PreconditionFailed</Code></Error>")
        }
        let content = ObjectContent.data(Data("x".utf8))
        let old = ETag(rawValue: "\"e0\""), gone = ETag(rawValue: "\"gone\"")
        #expect(try await s3.put("k", content, if: .unchanged(Self.etag))
            == .written(ETag(rawValue: "\"e2\"")))
        #expect(try await s3.put("k", content, if: .unchanged(old)) == .refused)
        #expect(try await s3.put("k", content, if: .unchanged(gone)) == .refused)
        #expect(try await s3.put("k", content, if: .absent) == .refused)
        #expect(requests.last?.value(forHTTPHeaderField: "If-None-Match") == "*")
        #expect(try await s3.get("k", unless: Self.etag) == .unchanged)
        #expect(try await s3.get("k", range: 2..<5, of: Self.etag)
            == .bytes(Data("nte".utf8)))
        #expect(requests.last?.value(forHTTPHeaderField: "Range") == "bytes=2-4")
        #expect(try await s3.get("k", range: 2..<5, of: old) == .changed)
        #expect(try await s3.get("k", range: 2..<5, of: gone) == .absent)
        // Fewer bytes than asked for are not taken for the part.
        await #expect(throws: ObjectStoreError.self) {
            try await s3.get("k", range: 2..<6, of: Self.etag)
        }
    }

    /// Whoever answers so isn't known to have the object: S3 gives each write its version, with
    /// status 200.
    @Test(arguments: [(200, [:]), (201, Self.headers), (204, Self.headers)])
    func successesThatSayNothing(status: Int, headers: [String: String]) async throws {
        let s3 = store { _ in .init(status, headers) }
        for condition in [WriteCondition.none, .absent] {
            let error = await #expect(throws: ObjectStoreError.self) {
                try await s3.put("k", .data(Data()), if: condition)
            }
            #expect(error?.mayHaveWritten == true)
        }
    }

    /// Only an answer that refuses the request itself says that nothing was
    /// written.
    @Test(arguments: [
        (400, false), (403, false), (408, true), (409, true), (429, true), (500, true),
        (503, true),
    ]) func failedWrites(status: Int, mayHaveWritten: Bool) async throws {
        let s3 = store { _ in .init(status) }
        do {
            _ = try await s3.put("k", .data(Data()), if: .absent)
            Issue.record("HTTP \(status) was taken for an answer")
        } catch let error as ObjectStoreError {
            #expect(error.mayHaveWritten == mayHaveWritten)
        }
    }
}
