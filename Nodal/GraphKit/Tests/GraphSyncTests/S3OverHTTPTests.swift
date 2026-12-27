import Foundation
import Testing
@testable import GraphSync

/// `S3ObjectStore` over real HTTP, beyond what `HTTPObjectStoreTests` tests.
@Suite struct S3OverHTTPTests {
    @Test func namesTheReasonOfARefusal() async throws {
        let server = try await LocalS3Server()
        func code(_ store: S3ObjectStore) async throws -> String? {
            do {
                try await store.put("k", .data(Data("x".utf8)))
                return nil
            } catch ObjectStoreError.http(_, let code, _, _) { return code }
        }
        var wrong = LocalS3Server.credentials
        wrong.secretAccessKey += "x"
        #expect(try await code(server.client(credentials: wrong)) == "SignatureDoesNotMatch")
        wrong.accessKeyID = "OTHER"
        #expect(try await code(server.client(credentials: wrong)) == "InvalidAccessKeyId")
        #expect(try await code(server.client(bucket: "other")) == "NoSuchBucket")
        #expect(try await code(server.client()) == nil)
        #expect(await server.objects.keys == ["k"])
    }

    @Test func refusesAWrongClock() async throws {
        // Too far off for the service: it refuses, and the offset says why.
        let refusing = try await LocalS3Server(clockAhead: -3600)
        let refused = refusing.client()
        do {
            try await refused.put("k", .data(Data()))
            Issue.record("the request wasn't refused")
        } catch ObjectStoreError.http(let status, let code, _, _) {
            #expect((status, code) == (403, "RequestTimeTooSkewed"))
        }
        let refusedOffset = try #require(await refused.clockOffset())
        #expect(abs(refusedOffset - 3_600_000) < 5_000)
    }
}
