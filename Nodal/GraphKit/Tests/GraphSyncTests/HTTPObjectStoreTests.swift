import Foundation
import GraphEncryption
import GraphLog
import GraphStore
import Testing
@testable import GraphLogStore
@testable import GraphSync

/// The services on this machine.
enum LocalServiceKind: CaseIterable {
    case s3, azure

    func server(
        pageSize: Int = 1000, clockAhead: TimeInterval = 0,
        onPart: @escaping LocalHTTPServer.OnPart = { _ in }
    ) async throws -> any LocalObjectServer {
        switch self {
        case .s3:
            try await LocalS3Server(pageSize: pageSize, clockAhead: clockAhead, onPart: onPart)
        case .azure:
            try await LocalAzureServer(pageSize: pageSize, clockAhead: clockAhead, onPart: onPart)
        }
    }

    func error(_ status: Int, _ code: String, _ message: String = "") -> LocalHTTPServer.Response {
        switch self {
        case .s3: LocalS3Server.error(status, code, message)
        case .azure: LocalAzureServer.error(status, code, message)
        }
    }
}

/// The stores on a service over real HTTP, against servers on this machine.
@Suite(.removingGraphs) struct HTTPObjectStoreTests {
    @Test(arguments: LocalServiceKind.allCases) func signsWhatItSends(kind: LocalServiceKind) async throws {
        let server = try await kind.server()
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

    /// A missing bucket isn't taken for missing objects.
    @Test(arguments: LocalServiceKind.allCases) func missingBucket(kind: LocalServiceKind) async throws {
        let store = try await kind.server().client(bucket: "other")
        await #expect(throws: ObjectStoreError.self) { try await store.get("k") }
        await #expect(throws: ObjectStoreError.self) { try await store.listAll(prefix: "") }
        await #expect(throws: ObjectStoreError.self) {
            try await store.put("k", .data(Data()), if: .unchanged(ETag(rawValue: "\"1\"")))
        }
    }

    @Test(arguments: LocalServiceKind.allCases) func listsPageByPage(kind: LocalServiceKind) async throws {
        let server = try await kind.server(pageSize: 3)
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

    /// A listing that ends early would pass for a bucket that lacks the rest.
    @Test(arguments: LocalServiceKind.allCases, [
        .init(status: 200), .init(status: 200, body: Data("<html><body/></html>".utf8)),
        .init(status: 500), .init(status: 404),
    ] as [LocalHTTPServer.Response])
    func laterPageThatFails(kind: LocalServiceKind, answer: LocalHTTPServer.Response) async throws {
        let server = try await kind.server(pageSize: 1)
        let store = server.client()
        for key in ["k1", "k2"] { try await store.put(key, .data(Data())) }
        let listed = Shared<[String]>([])
        await #expect {
            try await store.forEachPage(prefix: "k") { page in
                listed.change { $0 += page.objects.map(\.key) }
                server.inject(.answer(answer))
            }
        } throws: { error in
            switch error as? ObjectStoreError {
            case .http(let status, _, _, _): status == answer.status
            case .invalidResponse: answer.status == 200
            default: false
            }
        }
        #expect(listed.value == ["k1"])
        #expect(try await store.listAll(prefix: "k").objects.map(\.key) == ["k1", "k2"])
    }

    @Test(arguments: LocalServiceKind.allCases) func largeBodies(kind: LocalServiceKind) async throws {
        let server = try await kind.server()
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

    /// The parts are reported while they go up, not at the end: the service reads on only once what it
    /// has read was reported, and the connection doesn't hold all the rest meanwhile.
    @Test(.timeLimit(.forHangs), arguments: LocalServiceKind.allCases, [false, true])
    func slowUpload(kind: LocalServiceKind, isFile: Bool) async throws {
        let sent = Shared<[Int64]>([])
        let server = try await kind.server { arrived in
            while sent.value.last ?? 0 < arrived, (try? await Task.sleep(for: .milliseconds(1))) != nil {}
        }
        let data = Data(repeating: 1, count: 12_000_000)
        let file = temporaryGraphDirectory("content")
        try FileManager.default.createDirectory(
            at: file.deletingLastPathComponent(), withIntermediateDirectories: true)
        try data.write(to: file)
        try await server.client().put("k", isFile ? .file(file) : .data(data)) { bytes in
            sent.change { $0.append(bytes) }
        }
        // One before the end, which the server waits for. The connection may take the rest at once.
        #expect(sent.value.count > 1)
        #expect(sent.value == sent.value.sorted() && sent.value.last == 12_000_000)
    }

    /// Answers that say nothing of what became of the object.
    @Test(arguments: [
        (.s3, 409, "ConditionalRequestConflict"), (.s3, 429, "TooManyRequests"),
        (.s3, 500, "InternalError"), (.s3, 503, "SlowDown"), (.s3, 400, "RequestTimeout"),
        (.azure, 409, "ContainerBeingDeleted"), (.azure, 500, "OperationTimedOut"),
        (.azure, 503, "ServerBusy"),
    ] as [(LocalServiceKind, Int, String)])
    func unclearAnswers(kind: LocalServiceKind, status: Int, code: String) async throws {
        let server = try await kind.server()
        server.inject(.answer(kind.error(status, code, "Please try again.")))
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
    @Test(arguments: LocalServiceKind.allCases, [true, false])
    func lostConnections(kind: LocalServiceKind, afterApplying: Bool) async throws {
        let server = try await kind.server()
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

    /// A SAS would go along to the other host.
    @Test(arguments: LocalServiceKind.allCases) func followsNoRedirect(kind: LocalServiceKind) async throws {
        let (server, other) = (try await kind.server(), try await kind.server())
        let store = server.client()
        let everything: [() async throws -> Void] = [
            { _ = try await store.get("k") }, { try await store.put("k", .data(Data("x".utf8))) },
            { _ = try await store.head("k") }, { _ = try await store.listAll(prefix: "") },
            { _ = try await store.get("k", unless: nil, limit: 10) },
        ]
        for (status, body) in zip([301, 307, 302, 307, 308], everything) {
            var answer = kind.error(status, "Moved")
            answer.headers["Location"] = other.http.endpoint.absoluteString + "/graphs/k"
            server.inject(.answer(answer))
            do {
                try await body()
                Issue.record("the redirect was followed")
            } catch ObjectStoreError.http(let given, _, _, _) { #expect(given == status) }
        }
        #expect(server.requests.count == everything.count)
        #expect(other.requests.isEmpty)
    }

    @Test(arguments: LocalServiceKind.allCases) func answersCutShort(kind: LocalServiceKind) async throws {
        let server = try await kind.server()
        let store = server.client()
        try await store.put("k", .data(Data("content".utf8)))
        for _ in 0..<3 { server.inject(.cutShort) }
        await #expect(throws: ObjectStoreError.self) { try await store.get("k") }
        await #expect(throws: ObjectStoreError.self) {
            try await store.get("k", unless: nil, limit: 100)
        }
    }

    @Test(arguments: LocalServiceKind.allCases) func limits(kind: LocalServiceKind) async throws {
        let server = try await kind.server()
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

    /// No more than the limit is collected then either, so an answer that never ends does.
    @Test(.timeLimit(.forHangs), arguments: LocalServiceKind.allCases)
    func answersWithoutALength(kind: LocalServiceKind) async throws {
        let server = try await kind.server()
        let store = server.client()
        let data = Data((0..<100_000).map { UInt8(truncatingIfNeeded: $0 &* 31 >> 3) })
        try await store.put("k", .data(data))
        server.inject(.withoutLength(isEndless: false))
        guard case .object(let object) = try await store.get("k", unless: nil, limit: 100_000) else {
            Issue.record("the object was refused")
            return
        }
        #expect(object.data == data)
        for (limit, isEndless) in [(99_999, false), (250_000, true)] as [(Int64, Bool)] {
            server.inject(.withoutLength(isEndless: isEndless))
            guard case .tooLarge(let info) = try await store.get("k", unless: nil, limit: limit) else {
                Issue.record("more than the limit was collected")
                return
            }
            #expect(info.size == limit + 1)
        }
    }

    /// The engine must tell a stop from a failure.
    @Test(arguments: LocalServiceKind.allCases, [nil, 100] as [Int64?])
    func cancellation(kind: LocalServiceKind, limit: Int64?) async throws {
        let store = try await kind.server().client()
        let download = Task { try await store.get("k", unless: nil, limit: limit) }
        download.cancel()
        await #expect(throws: CancellationError.self) { try await download.value }
    }

    /// None of an engine's requests waits for another to end, which would use up its timeout.
    @Test(.timeLimit(.forHangs)) func connectionsForAllRequests() async throws {
        let options = EngineOptions(
            cache: FileManager.default.temporaryDirectory, deviceName: { "Mac" }, program: "test")
        let count = 3 * options.fetchesInFlight + options.filesInFlight
        let arrived = Shared(0)
        let server = try await LocalHTTPServer { _ in
            arrived.change { $0 += 1 }
            while arrived.value < count, (try? await Task.sleep(for: .milliseconds(5))) != nil {}
            return .init(status: 404)
        }
        let store = S3ObjectStore(
            configuration: S3Configuration(endpoint: server.endpoint, bucket: "b", region: "auto"),
            credentials: LocalS3Server.credentials, session: .patient(HTTPTransport.session.configuration))
        try await withThrowingTaskGroup { group in
            for number in 0..<count { group.addTask { _ = try await store.head("\(number)") } }
            try await group.waitForAll()
        }
        #expect(arrived.value == count)
    }

    @Test(arguments: LocalServiceKind.allCases) func clockSkew(kind: LocalServiceKind) async throws {
        let slow = try await kind.server(clockAhead: 600)
        let store = slow.client()
        let start = Date()
        try await store.put("k", .data(Data()))
        try await expectClockOffset(of: store, serverAhead: 600, since: start)
    }

    /// Two devices sync through the service, with failures on the way.
    @Test(arguments: LocalServiceKind.allCases) func syncsTwoDevices(kind: LocalServiceKind) async throws {
        let server = try await kind.server(pageSize: 2)
        let tests = try UploaderTests()
        let (a, b) = (try tests.makeStore(), try tests.makeStore())
        for store in [a, a, a, b, b] { try await store.write { _ = try $0.createNode() } }
        let remote = RemoteGraph(
            store: server.client(), prefix: "", keys: testKeys(),
            retries: RetryPolicy(attempts: 3) { _ in })
        for (store, other) in [(a, b), (b, a)] {
            server.inject(.answer(kind.error(503, "SlowDown")), .drop(afterApplying: true))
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

    /// Neither the bodies nor what goes with them, such as names and headers, say anything of the
    /// graph's content, its key, or the devices' names.
    @Test(arguments: LocalServiceKind.allCases)
    func requestsTellNothing(kind: LocalServiceKind) async throws {
        let server = try await kind.server()
        let clock = TimeBox()
        func device() async throws -> TestDevice {
            try await TestDevice(
                server.client(), clock, change: { $0.deviceName = { "nameOfTheDevice" } })
        }
        let a = try await device(), b = try await device()
        let text = Data(String(repeating: "wordInTheFile ", count: 300).utf8)
        let file = try a.store.content(text)
        try await a.store.write { change in
            let label = try change.createNode(), node = try change.createNode()
            try change.setData(.inline(Data("textOfTheLabel".utf8)), of: label)
            try change.setData(file, of: node)
            try change.insertEdge(LogEdge(source: .origin, label: label, sink: node))
        }
        for device in [a, b] { #expect(try await device.engine.completeCycle().error == nil) }
        let hash = try #require(file.hash)
        try await b.store.want(hash)
        #expect(try await b.engine.serveWants() == nil)
        #expect(try b.store.blobs.read(hash) == text)

        let key = testKeys().key
        var secrets = ["nameOfTheDevice", "wordInTheFile", "textOfTheLabel", key.code]
            .map { Data($0.utf8) }
        secrets += try await a.store.nodes().filter { $0 != .origin }
            .map { Data($0.description.utf8) }
        for bytes in try await a.store.changeIDs().union([hash.bytes, key.bytes]) {
            let hex = bytes.map { String(format: "%02x", $0) }.joined()
            secrets += [bytes, Data(hex.utf8), Data(bytes.base64EncodedString().utf8)]
        }
        for request in server.requests {
            let path = try #require(request.path.removingPercentEncoding)
            let sent = Data("\(path) \(request.query) \(request.headers)".utf8) + request.body
            for secret in secrets { #expect(sent.range(of: secret) == nil, "\(path)") }
        }
        for folder in ["/devices/v1/", "/ops/v1/", "/blobs/v1/"] {
            #expect(server.requests.contains { $0.method == "PUT" && $0.path.contains(folder) })
        }
    }
}
