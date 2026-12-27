import Foundation
import Testing
@testable import GraphSync

/// `AzureObjectStore`, beyond what `HTTPObjectStoreTests` tests.
@Suite struct AzureObjectStoreTests {
    /// What a request fails with, in words.
    func message(_ body: () async throws -> Void) async -> String {
        do {
            try await body()
            return "no error"
        } catch { return "\(error)" }
    }

    // MARK: Conditions

    static let openAnswers = [
        LocalAzureServer.Open(),
        .init(existing: (409, "BlobAlreadyExists"), missing: (404, "BlobNotFound")),
        .init(existing: (412, "TargetConditionNotMet"), missing: (412, "TargetConditionNotMet")),
    ]

    @Test(arguments: openAnswers.indices) func refusals(i: Int) async throws {
        let server = try await LocalAzureServer(open: Self.openAnswers[i])
        let store = server.client()
        let content = ObjectContent.data(Data("x".utf8))
        #expect(try await store.put("k", content, if: .unchanged(ETag(rawValue: "\"9\""))) == .refused)
        guard case .written(let etag) = try await store.put("k", content, if: .absent) else {
            Issue.record("the first write was refused")
            return
        }
        #expect(try await store.put("k", content, if: .absent) == .refused)
        guard case .written(let next) = try await store.put("k", content, if: .unchanged(etag)) else {
            Issue.record("the second write was refused")
            return
        }
        #expect(next != etag)
        #expect(try await store.put("k", content, if: .unchanged(etag)) == .refused)
        #expect(try await store.get("k", range: 0..<1, of: etag) == .changed)
        #expect(server.requests.allSatisfy { !$0.headers.keys.contains("authorization") })
    }

    /// The other reasons for these statuses say nothing about the condition.
    @Test(arguments: [
        (412, "LeaseIdMissing", false), (412, "LeaseIdMismatchWithBlobOperation", false),
        (409, "LeaseAlreadyPresent", true), (409, "SnapshotsPresent", true),
        (404, "ContainerNotFound", false), (404, "ResourceNotFound", false),
        (400, "Md5Mismatch", false), (503, "ServerBusy", true),
    ])
    func otherReasons(status: Int, code: String, mayHaveWritten: Bool) async throws {
        let server = try await LocalAzureServer()
        for condition in [WriteCondition.absent, .unchanged(ETag(rawValue: "\"1\"")), .none] {
            server.inject(.answer(LocalAzureServer.error(status, code)))
            do {
                let result = try await server.client().put("k", .data(Data()), if: condition)
                Issue.record("\(code) was taken for \(result)")
            } catch let error as ObjectStoreError {
                #expect(error.mayHaveWritten == mayHaveWritten)
                #expect("\(error)".contains(code))
                #expect("\(error)".contains("(blob-leased)") == code.hasPrefix("Lease"))
            }
        }
    }

    /// The answer to a HEAD has no body, so only a header tells one from the other.
    @Test func missingContainer() async throws {
        let server = try await LocalAzureServer()
        #expect(try await server.client().head("k") == nil)
        let other = server.client(bucket: "other")
        let expected = "there is no container other in this storage account (HTTP 404, ContainerNotFound)"
        #expect(await message { _ = try await other.head("k") }.hasSuffix(expected))
        #expect(await message { _ = try await other.get("k") }.hasSuffix(expected))
        #expect(await message { try await other.delete("k") }.hasSuffix(expected))
        #expect(await message { _ = try await other.listAll(prefix: "") }.hasSuffix(expected))
    }

    // MARK: Listings

    /// The start is exclusive, wherever it is, as in the other stores.
    @Test(arguments: [1, 2, 1000]) func listsLikeTheOtherStores(pageSize: Int) async throws {
        let server = try await LocalAzureServer(pageSize: pageSize)
        let memory = InMemoryObjectStore()
        let store = server.client()
        for key in ["p/a/1", "p/a/2", "p/b/1", "p/c", "p/c-", "p/c.", "p/c0", "p/d/x/y", "q/z", "p/a"] {
            try await store.put(key, .data(Data(key.utf8)))
            try await memory.put(key, .data(Data(key.utf8)))
        }
        for prefix in ["", "p/", "p/a", "q/", "r/"] {
            for delimiter in [nil, "/"] {
                for start in [nil, "a", "p/", "p/a", "p/a/2", "p/b/", "p/c", "p/c.", "z"] {
                    let a = try await store.listAll(
                        prefix: prefix, delimiter: delimiter, startAfter: start)
                    let b = try await memory.listAll(
                        prefix: prefix, delimiter: delimiter, startAfter: start)
                    #expect(a.objects.map(\.key) == b.objects.map(\.key), "\(prefix) \(start ?? "")")
                    #expect(a.commonPrefixes == b.commonPrefixes, "\(prefix) \(start ?? "")")
                }
            }
        }
        #expect(try await store.list(
            prefix: "p/", delimiter: nil, startAfter: nil, continuationToken: nil, maxKeys: 1)
            .objects.map(\.key) == ["p/a"])
    }

    /// A listing gives ETags as the headers do, so that they can be compared.
    @Test func etagsAreEqualEverywhere() async throws {
        let server = try await LocalAzureServer()
        let store = server.client()
        let etag = try await store.put("k", .data(Data("x".utf8)))
        #expect(etag.rawValue == "\"1\"")
        #expect(try await store.listAll(prefix: "").objects.first?.etag == etag)
        #expect(try await store.head("k")?.etag == etag)
        #expect(try await store.get("k")?.etag == etag)
    }

    static func page(_ blobs: String, _ end: String = "<NextMarker />") -> Data {
        Data("""
            <?xml version="1.0" encoding="utf-8"?><EnumerationResults ServiceEndpoint="https://a/" \
            ContainerName="c"><Prefix>p</Prefix><Blobs>\(blobs)</Blobs>\(end)</EnumerationResults>
            """.utf8)
    }

    static func blob(name: String = "<Name>k</Name>", _ properties: String) -> String {
        "<Blob>\(name)<Properties>\(properties)</Properties></Blob>"
    }

    static let properties = "<Last-Modified>Wed, 21 Oct 2026 07:00:00 GMT</Last-Modified>"
        + "<Etag>0x8D</Etag><Content-Length>7</Content-Length>"

    @Test func parsesListings() throws {
        let info = ObjectInfo(
            key: "k", size: 7, etag: ETag(rawValue: "\"0x8D\""),
            lastModified: Date(timeIntervalSince1970: 1_792_566_000))
        let (page, isHierarchical) = try #require(EnumerationResultsParser.parse(Self.page(
            Self.blob(Self.properties)
                + Self.blob(name: "<Name Encoded=\"true\">a%EF%BF%BE%26</Name>",
                    Self.properties.replacing("0x8D", with: "\"0x8D\""))
                + "<BlobPrefix><Name>p/</Name></BlobPrefix>",
            "<NextMarker>2!4&amp;=</NextMarker>")))
        #expect(!isHierarchical)
        #expect(page.objects.first == info)
        #expect(page.objects.last?.key == "a\u{FFFE}&")
        #expect(page.objects.last?.etag == info.etag)
        #expect(page.commonPrefixes == ["p/"])
        #expect(page.nextContinuationToken == "2!4&=")
        // Few entries, or none, end no listing.
        #expect(EnumerationResultsParser.parse(Self.page("", "<NextMarker>m</NextMarker>"))?.0
            .nextContinuationToken == "m")
    }

    @Test(arguments: [
        page("", ""), page(blob("")), page(blob(name: "", properties)),
        page(blob(properties.replacing("7<", with: "x<"))),
        page(blob(properties.replacing("<Etag>0x8D</Etag>", with: ""))),
        page(blob(properties.replacing("Wed, 21 Oct 2026", with: "2026-10-21"))),
        page(blob(name: "<Name Encoded=\"true\">%ZZ</Name>", properties)),
        page("<BlobPrefix></BlobPrefix>"), page("", "<NextMarker /><NextMarker />"),
        page("</Blobs><Blobs>"), Data("<EnumerationResults><NextMarker /></EnumerationResults>".utf8), page("").dropLast(5), Data(),
        Data("<a><EnumerationResults><NextMarker /></EnumerationResults></a>".utf8),
        Data("<html><body/></html>".utf8),
    ]) func answersThatAreNoListing(xml: Data) {
        #expect(EnumerationResultsParser.parse(xml) == nil)
    }

    /// Names with a prefix of XML are the same names.
    @Test func namespacesInAListing() throws {
        let xml = String(decoding: Self.page(Self.blob(Self.properties)), as: UTF8.self)
            .replacing("<EnumerationResults ", with: "<EnumerationResults xmlns:a=\"urn:a\" ")
            .replacing("Blobs>", with: "a:Blobs>").replacing("Blob>", with: "a:Blob>")
        #expect(xml.contains("</a:Blobs>"))
        #expect(EnumerationResultsParser.parse(Data(xml.utf8))?.0.objects.count == 1)
    }

    /// What doesn't fit the request is no listing, or it would seem to have fewer objects.
    @Test func listingsOfAnotherRequest() async throws {
        let server = try await LocalAzureServer()
        let store = server.client()
        func list(_ xml: Data, _ marker: String? = nil) async throws {
            server.inject(.answer(.init(status: 200, body: xml)))
            _ = try await store.list(
                prefix: "k", delimiter: nil, startAfter: nil, continuationToken: marker, maxKeys: nil)
        }
        try await list(Self.page(Self.blob(Self.properties)))
        for (xml, marker) in [
            (Self.page("<BlobPrefix><Name>k/</Name></BlobPrefix>"), nil),
            (Self.page(Self.blob(name: "<Name>other</Name>", Self.properties)), nil),
            (Self.page("", "<NextMarker>m</NextMarker>"), "m"),
        ] {
            await #expect(throws: ObjectStoreError.self) { try await list(xml, marker) }
        }
    }

    /// A page without entries before the end isn't an empty place.
    @Test func emptyPagesBeforeTheFirstObject() async throws {
        let server = try await LocalAzureServer()
        let store = server.client()
        for i in 1...2 {
            server.inject(.answer(.init(
                status: 200, body: Self.page("", "<NextMarker>\(Data("k\(i)".utf8).base64EncodedString())</NextMarker>"))))
        }
        try await server.objects.put("k9", .data(Data()))
        #expect(try await !RemoteGraph.isEmpty("k", in: store))
        #expect(server.requests.count == 3)
        #expect(try await RemoteGraph.isEmpty("l", in: store))
    }

    /// Only the status of the documentation says that a write took effect.
    @Test(arguments: [200, 202, 204]) func otherSuccesses(status: Int) async throws {
        let server = try await LocalAzureServer()
        server.inject(.answer(.init(status: status, headers: ["ETag": "\"1\""])))
        do {
            _ = try await server.client().put("k", .data(Data()), if: .absent)
            Issue.record("HTTP \(status) was taken for a write")
        } catch let error as ObjectStoreError { #expect(error.mayHaveWritten) }
    }

    // MARK: Hierarchical namespaces

    @Test func refusesAHierarchicalNamespace() async throws {
        let server = try await LocalAzureServer(open: .init(), isHierarchical: true)
        let store = server.client()
        // An empty container doesn't show it.
        #expect(try await store.listAll(prefix: "").objects.isEmpty)
        try await store.put("k", .data(Data()))
        for body: () async throws -> Void in [
            { _ = try await store.listAll(prefix: "") }, { _ = try await store.head("k") },
            { _ = try await store.get("k") },
        ] {
            #expect(await message(body).hasSuffix("(hierarchical-namespace)"))
        }
    }

    // MARK: The SAS

    static let endpoint = URL(string: "https://account.blob.core.windows.net")!
    static let fake = "sv=2024-11-04&si=mac-2026-12&sr=c&sig=FAKE%2Bfake%2F%3D"
    static let accountKey = Data(repeating: 0xfb, count: 64).base64EncodedString()

    func parse(_ text: String) throws(AzureSASError) -> AzureSAS {
        try AzureSAS(text, endpoint: Self.endpoint, container: "graphs")
    }

    @Test(arguments: [
        "", "?", "https://account.blob.core.windows.net/graphs?",
        "https://ACCOUNT.blob.core.windows.net/graphs/?restype=container&comp=list&",
    ]) func formsOfASAS(before: String) throws {
        let sas = try parse(" \(before)\(Self.fake)\n")
        #expect(sas.policy == "mac-2026-12")
        #expect(sas.query == "si=mac-2026-12&sig=FAKE%2Bfake%2F%3D&sr=c&sv=2024-11-04")
        #expect(try parse(sas.query) == sas)
    }

    @Test(arguments: [
        ("", .unreadable), ("secret", .unreadable), ("si=a&sr=c&sig=", .unreadable),
        ("si=a&si=b&sr=c&sig=x", .unreadable), ("si=a&sr=c&sig=%ZZ", .unreadable),
        ("graphs?\(fake)", .unreadable),
        ("https://account.blob.core.windows.net/other?\(fake)", .otherContainer("graphs")),
        ("https://account.blob.core.windows.net/graphs/k?\(fake)", .otherContainer("graphs")),
        ("https://another.blob.core.windows.net/graphs?\(fake)", .otherContainer("graphs")),
        ("sv=2024-11-04&sp=rl&se=2027-01-01&sr=c&sig=x", .noPolicy),
        ("sv=2024-11-04&si=a&sr=b&sig=x", .notForAContainer),
        ("sv=2024-11-04&si=a&sig=x", .notForAContainer), ("si=a&sr=c&sig=x", .unreadable),
        ("sv=2013-08-15&si=a&sr=c&sig=x", .tooOld),
        // Each of these would change what every request asks for.
        ("https://account.blob.core.windows.net/graphs?restype=container&comp=list&delimiter=%2F&\(fake)",
         .otherParameters),
        ("\(fake)&marker=x", .otherParameters), ("\(fake)&rsce=gzip", .otherParameters),
        ("\(fake)&api-version=2012-02-12", .otherParameters),
        (accountKey, .accountKey), (" \(accountKey)\n", .accountKey),
        ("DefaultEndpointsProtocol=https;AccountName=account;AccountKey=\(accountKey);"
            + "EndpointSuffix=core.windows.net", .accountKey),
        // too short for a key
        (Data(repeating: 1, count: 32).base64EncodedString(), .otherParameters),
    ] as [(String, AzureSASError)]) func textsThatAreNoSAS(text: String, error: AzureSASError) {
        #expect(throws: error) { try parse(text) }
    }

    /// Nothing that a user or a log can see has the signature, or the query that it is in.
    @Test func neverShowsTheSignature() async throws {
        let server = try await LocalAzureServer()
        let sas = LocalAzureServer.sas()
        let encoded = String(sas.split(separator: "=").last!)
        let decoded = encoded.removingPercentEncoding!
        #expect(encoded != decoded)
        var texts: [String] = []
        func note(_ value: Any) {
            texts += ["\(value)", String(reflecting: value)]
            var dumped = ""
            dump(value, to: &dumped)
            texts.append(dumped)
        }
        func fail(_ body: () async throws -> Void) async {
            do {
                try await body()
                Issue.record("nothing failed")
            } catch {
                note(error)
                note(error as NSError)
                note((error as NSError).userInfo)
                texts.append(error.localizedDescription)
            }
        }
        let store = server.client()
        note(store)
        note(S3Credentials(accessKeyID: LocalAzureServer.policy, secretAccessKey: sas))
        note(try AzureSAS(sas, endpoint: Self.endpoint, container: "graphs"))
        let everything: [() async throws -> Void] = [
            { _ = try await store.get("k") }, { try await store.put("k", .data(Data())) },
            { _ = try await store.head("k") }, { try await store.delete("k") },
            { _ = try await store.listAll(prefix: "") },
            { _ = try await store.get("k", range: 0..<1, of: ETag(rawValue: "\"1\"")) },
            { _ = try await store.get("k", unless: nil, limit: 10) },
        ]
        for body in everything {
            // URLSession sends a read again by itself.
            for _ in 0..<5 { server.inject(.drop(afterApplying: false)) }
            await fail(body)
            server.http.clearFaults()
            // The service could repeat what it got.
            server.inject(.answer(LocalAzureServer.error(
                400, "InvalidQueryParameterValue", "Not good: \(decoded) \(encoded.lowercased())")))
            await fail(body)
            server.inject(.answer(LocalAzureServer.error(
                400, "sig=\(decoded)", "?si=x&sig=\(decoded.replacing("=", with: "%3D"))")))
            await fail(body)
        }
        server.setPolicies([:])
        for body in everything { await fail(body) }
        let nowhere = try AzureObjectStore(
            endpoint: URL(string: "https://nowhere.invalid")!, container: "graphs",
            credentials: S3Credentials(accessKeyID: "", secretAccessKey: sas))
        await fail { _ = try await nowhere.get("k") }
        for text in ["https://account.blob.core.windows.net/other?\(sas)", "\(sas)&\(sas)"] {
            do { _ = try parse(text) } catch { note(error) }
        }
        #expect(texts.count > 80)
        for text in texts {
            #expect(!text.lowercased().contains(encoded.lowercased()))
            #expect(!text.contains(decoded))
            // Only as the example of a SAS.
            #expect(!text.replacing("sig=<signature>", with: "").contains("sig="))
        }
    }

    // MARK: Messages

    @Test func saysWhatIsWrongWithTheSAS() async throws {
        let server = try await LocalAzureServer()
        let store = server.client()
        server.setPolicies([:])
        let revoked = await message { _ = try await store.head("k") }
        #expect(revoked.hasPrefix("Object storage refused HEAD k: the SAS of the policy mac-2026-12 isn't valid."))
        for part in ["expired", "revoked", "30 seconds", "key of the storage account", "new name", "ge sync set-credentials"] {
            #expect(revoked.contains(part))
        }
        #expect(revoked.hasSuffix("(HTTP 403, AuthenticationFailed)"))

        server.setPolicies([LocalAzureServer.policy: ""])
        for (right, body) in [
            ("read", { _ = try await store.head("k") }), ("list", { _ = try await store.listAll(prefix: "") }),
            ("create and write", { try await store.put("k", .data(Data())) }),
            ("delete", { try await store.delete("k") }),
        ] as [(String, () async throws -> Void)] {
            let text = await message(body)
            #expect(text.contains("doesn't give the right to \(right) objects"))
            #expect(text.hasSuffix("(HTTP 403, AuthorizationPermissionMismatch)"))
        }

        // It works again with the policy, and without the right to delete.
        server.setPolicies([LocalAzureServer.policy: "rcwl"])
        try await store.put("k", .data(Data()))
        #expect(try await store.listAll(prefix: "").objects.count == 1)
    }

    /// Other errors keep the service's words, on one line.
    @Test func otherErrors() async throws {
        let server = try await LocalAzureServer()
        server.inject(.answer(LocalAzureServer.error(
            403, "KeyNotAllowed", "Key based authentication is not permitted on this storage account.")))
        #expect(await message { _ = try await server.client().get("k") }
            == "Object storage refused GET k: Key based authentication is not permitted on this "
                + "storage account. (HTTP 403, KeyNotAllowed)")
        let tooLarge = ObjectStoreError.http(
            status: 413, code: "RequestBodyTooLarge", message: nil, request: "PUT k")
        #expect(tooLarge.isAboutTheSize)
    }

    @Test(arguments: [
        ("https://a.blob.core.windows.net", true), ("https://A.BLOB.core.windows.net/", true),
        ("https://blob.core.windows.net.example.com", false), ("https://s3.amazonaws.com", false),
        ("file:///tmp", false),
    ]) func knowsAzureByTheHost(endpoint: String, isAzure: Bool) {
        #expect(AzureObjectStore.isAzure(URL(string: endpoint)!) == isAzure)
    }
}
