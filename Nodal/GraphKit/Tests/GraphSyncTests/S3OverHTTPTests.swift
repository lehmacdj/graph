import Foundation
import GraphEncryption
import GraphLog
import GraphStore
import Testing
@testable import GraphLogStore
@testable import GraphSync

/// `S3ObjectStore` over real HTTP, against a server on this machine.
@Suite struct S3OverHTTPTests {
    @Test func signsWhatItSends() async throws {
        let server = try await LocalS3Server()
        let store = server.client()
        // Characters that are encoded, or that something might encode twice.
        for key in ["p/a b+c", "p/%2F&=?#", "p/\u{e9}/\u{1F600}", "p/~-_.!*'()", "p/a:b@c,d;e"] {
            let etag = try await store.put(key, .data(Data(key.utf8)))
            #expect(await server.objects.object(key) == Data(key.utf8))
            #expect(try await store.get(key)?.data == Data(key.utf8))
            #expect(try await store.head(key)?.etag == etag)
            let listed = try await store.listAll(prefix: key)
            #expect(listed.objects.map(\.key) == [key])
            #expect(listed.objects.first?.etag == etag)
            try await store.delete(key)
            #expect(try await store.head(key) == nil)
        }
        #expect(server.requests.allSatisfy { $0.headers["accept-encoding"] == "identity" })
    }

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

    /// A missing bucket isn't taken for missing objects.
    @Test func missingBucket() async throws {
        let store = try await LocalS3Server().client(bucket: "other")
        await #expect(throws: ObjectStoreError.self) { try await store.get("k") }
        await #expect(throws: ObjectStoreError.self) { try await store.listAll(prefix: "") }
        await #expect(throws: ObjectStoreError.self) {
            try await store.put("k", .data(Data()), if: .unchanged(ETag(rawValue: "\"1\"")))
        }
    }

    @Test func listsPageByPage() async throws {
        let server = try await LocalS3Server(pageSize: 3)
        let store = server.client()
        let keys = (0..<10).map { "p/\($0 / 4)/\($0)" }
        for key in keys { try await store.put(key, .data(Data(key.utf8))) }
        try await store.put("q", .data(Data()))
        let before = server.requests.count
        #expect(try await store.listAll(prefix: "p/").objects.map(\.key) == keys)
        #expect(server.requests.count - before == 4)
        #expect(try await store.listAll(prefix: "p/", delimiter: "/").commonPrefixes
            == ["p/0/", "p/1/", "p/2/"])
        #expect(try await store.listAll(prefix: "p/", startAfter: "p/1/5").objects.map(\.key)
            == Array(keys[6...]))
        #expect(try await store.listAll(prefix: "none").objects == [])
    }

    @Test func largeBodies() async throws {
        let server = try await LocalS3Server()
        let store = server.client()
        let data = Data((0..<9_000_000).map { UInt8(truncatingIfNeeded: $0 &* 31 >> 3) })
        let file = temporaryGraphDirectory("content")
        try FileManager.default.createDirectory(
            at: file.deletingLastPathComponent(), withIntermediateDirectories: true)
        try data.write(to: file)
        let etag = try await store.put("k", .file(file))
        #expect(try await store.get("k")?.data == data)
        #expect(try await store.get("k", range: 4_000_000..<8_000_000, of: etag)
            == .bytes(data[4_000_000..<8_000_000]))
    }

    /// The parts are reported while they go up, not at the end.
    @Test(arguments: [false, true]) func slowUpload(isFile: Bool) async throws {
        let server = try await LocalS3Server(pause: .milliseconds(100))
        let data = Data(repeating: 1, count: 12_000_000)
        let file = temporaryGraphDirectory("content")
        try FileManager.default.createDirectory(
            at: file.deletingLastPathComponent(), withIntermediateDirectories: true)
        try data.write(to: file)
        let start = ContinuousClock.now
        let times = Shared<[Duration]>([])
        try await server.client().put("k", isFile ? .file(file) : .data(data)) {
            times.change { $0.append(.now - start) }
        }
        #expect(times.value.count > 2)
        #expect(times.value[0] < (.now - start) / 2)
    }

    /// Answers that say nothing of what became of the object.
    @Test(arguments: [
        (409, "ConditionalRequestConflict"), (429, "TooManyRequests"),
        (500, "InternalError"), (503, "SlowDown"),
    ])
    func unclearAnswers(status: Int, code: String) async throws {
        let server = try await LocalS3Server()
        server.inject(.answer(.error(status, code, "Please try again.")))
        do {
            _ = try await server.client().put("k", .data(Data()), if: .absent)
            Issue.record("the answer was taken for a success")
        } catch let error as ObjectStoreError {
            #expect(error.mayHaveWritten)
            #expect(error.description == "Object storage refused PUT k: Please try again. "
                + "(HTTP \(status), \(code))")
        }
        // The client leaves trying again to the engine.
        #expect(server.requests.count == 1)
    }

    /// URLSession doesn't send a write again by itself: that would turn a write
    /// that took effect into a refused one.
    @Test(arguments: [true, false]) func lostConnections(afterApplying: Bool) async throws {
        let server = try await LocalS3Server()
        let store = server.client()
        // The first request opens a connection that the second one uses.
        for reused in [false, true] {
            let key = "k\(reused)"
            if reused { _ = try await store.head(key) }
            let before = server.requests.count
            server.inject(.drop(afterApplying: afterApplying))
            do {
                let result = try await store.put(key, .data(Data("x".utf8)), if: .absent)
                Issue.record("the lost answer was taken for \(result)")
            } catch let error as ObjectStoreError { #expect(error.mayHaveWritten) }
            #expect(server.requests.count - before == 1)
            #expect((await server.objects.object(key) != nil) == afterApplying)
        }
    }

    @Test func answersCutShort() async throws {
        let server = try await LocalS3Server()
        let store = server.client()
        try await store.put("k", .data(Data("content".utf8)))
        for _ in 0..<3 { server.inject(.cutShort) }
        await #expect(throws: ObjectStoreError.self) { try await store.get("k") }
        await #expect(throws: ObjectStoreError.self) {
            try await store.get("k", unless: nil, limit: 100)
        }
    }

    @Test func limits() async throws {
        let server = try await LocalS3Server()
        let store = server.client()
        let data = Data(repeating: 5, count: 3_000_000)
        let etag = try await store.put("k", .data(data))
        guard case .tooLarge(let info) = try await store.get("k", unless: nil, limit: 2_999_999)
        else {
            Issue.record("the object was downloaded")
            return
        }
        #expect(info.size == 3_000_000)
        #expect(info.etag == etag)
        guard case .object(let object) = try await store.get("k", unless: nil, limit: 3_000_000)
        else {
            Issue.record("the object was refused")
            return
        }
        #expect(object.data == data)
        #expect(try await store.get("k", unless: etag, limit: 1) == .unchanged)
        #expect(try await store.get("none", unless: nil, limit: 1) == .absent)
    }

    /// The engine must tell a stop from a failure.
    @Test(arguments: [nil, 100] as [Int64?]) func cancellation(limit: Int64?) async throws {
        let store = try await LocalS3Server().client()
        let download = Task { try await store.get("k", unless: nil, limit: limit) }
        download.cancel()
        await #expect(throws: CancellationError.self) { try await download.value }
    }

    @Test func clockSkew() async throws {
        let slow = try await LocalS3Server(clockAhead: 600)
        let store = slow.client()
        try await store.put("k", .data(Data()))
        let offset = try #require(await store.clockOffset())
        #expect(abs(offset + 600_000) < 5_000)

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

    /// Two devices sync through the service, with failures on the way.
    @Test func syncsTwoDevices() async throws {
        let server = try await LocalS3Server(pageSize: 2)
        let tests = try UploaderTests()
        let (a, b) = (try tests.makeStore(), try tests.makeStore())
        for store in [a, a, a, b, b] { try await store.write { _ = try $0.createNode() } }
        let remote = RemoteGraph(
            store: server.client(), prefix: "", keys: testKeys(),
            retries: RetryPolicy(attempts: 3) { _ in })
        for (store, other) in [(a, b), (b, a)] {
            server.inject(.answer(.error(503, "SlowDown")), .drop(afterApplying: true))
            // A read that fails ends the pass, and the engine starts another.
            while true {
                do {
                    try await tests.upload(store, to: remote)
                    try await tests.download(try await store.deviceID(), from: remote, into: other)
                    break
                } catch is ObjectStoreError {}
            }
        }
        #expect(try await a.nodes().count == 6)
        #expect(try await a.nodes() == b.nodes())
    }
}
