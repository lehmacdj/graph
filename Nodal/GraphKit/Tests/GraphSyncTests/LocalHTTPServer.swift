import Foundation
import Network
import Synchronization
import Testing
@testable import GraphSync

/// Real HTTP on this machine, for the tests of stores. It logs the requests, and faults can
/// take the place of answers.
final class LocalHTTPServer: Sendable {
    struct Request: Sendable {
        var method: String
        /// As it was sent, still percent-encoded.
        var path: String
        var query: String
        /// By lowercase name.
        var headers: [String: String]
        var body: Data
    }

    struct Response: Sendable {
        var status: Int
        var headers: [String: String] = [:]
        var body = Data()
    }

    /// What happens to a request instead of the usual.
    enum Fault: Sendable {
        case answer(Response)
        /// The connection closes before the request takes effect, or after.
        case drop(afterApplying: Bool)
        /// The answer says that it is longer than what is sent of it.
        case cutShort
        /// The answer doesn't say how long it is. It goes on until the connection closes, which the
        /// server does after the body, or never.
        case withoutLength(isEndless: Bool)
    }

    /// How far this server's clock is ahead.
    private let clockAhead: TimeInterval
    /// How long it waits after each part of a body.
    private let pause: Duration
    private let answer: @Sendable (Request) async -> Response
    private let listener: NWListener
    private let queue = DispatchQueue(label: "LocalS3Server")
    private let faults = Mutex<[Fault]>([])
    private let log = Mutex<[Request]>([])

    var requests: [Request] { log.withLock { $0 } }

    /// The next requests meet these, one each.
    func inject(_ next: Fault...) { faults.withLock { $0 += next } }

    func clearFaults() { faults.withLock { $0 = [] } }

    init(
        clockAhead: TimeInterval, pause: Duration,
        answer: @escaping @Sendable (Request) async -> Response
    ) async throws {
        self.clockAhead = clockAhead
        self.pause = pause
        self.answer = answer
        let parameters = NWParameters.tcp
        parameters.requiredLocalEndpoint = .hostPort(host: "127.0.0.1", port: .any)
        listener = try NWListener(using: parameters)
        let (states, continuation) = AsyncStream.makeStream(of: NWListener.State.self)
        listener.stateUpdateHandler = { continuation.yield($0) }
        listener.newConnectionHandler = { [weak self] connection in
            guard let self else { return connection.cancel() }
            connection.start(queue: queue)
            Task { await self.serve(connection) }
        }
        listener.start(queue: queue)
        for await state in states {
            if case .ready = state { return }
            if case .failed(let error) = state { throw error }
        }
    }

    deinit { listener.cancel() }

    var endpoint: URL { URL(string: "http://127.0.0.1:\(listener.port!.rawValue)")! }

    private func serve(_ connection: NWConnection) async {
        defer { connection.cancel() }
        var buffer = Data()
        while let request = try? await read(connection, &buffer) {
            log.withLock { $0.append(request) }
            let fault = faults.withLock { $0.isEmpty ? nil : $0.removeFirst() }
            var response: Response
            var (missing, hasLength, isEndless) = (0, true, false)
            switch fault {
            case .answer(let answer): response = answer
            case .drop(let afterApplying):
                if afterApplying { _ = await answer(request) }
                return
            case .cutShort:
                response = await answer(request)
                missing = 10
            case .withoutLength(let endless):
                response = await answer(request)
                (hasLength, isEndless) = (false, endless)
            case nil: response = await answer(request)
            }
            let length = response.headers["Content-Length"] ?? String(response.body.count + missing)
            response.headers["Content-Length"] = response.status == 304 || !hasLength ? nil : length
            response.headers["Date"] = response.headers["Date"]
                ?? Self.httpDate(Date().addingTimeInterval(clockAhead))
            var head = "HTTP/1.1 \(response.status) Status\r\n"
            for (name, value) in response.headers { head += "\(name): \(value)\r\n" }
            let body = request.method == "HEAD" ? Data() : response.body
            var isSent = await Self.send(Data((head + "\r\n").utf8) + body, connection)
            while isEndless, isSent { isSent = await Self.send(body, connection) }
            if missing > 0 || !hasLength { return }
        }
    }

    /// - Returns: false if the connection is closed.
    private static func send(_ data: Data, _ connection: NWConnection) async -> Bool {
        await withCheckedContinuation { done in
            connection.send(
                content: data, completion: .contentProcessed { done.resume(returning: $0 == nil) })
        }
    }

    private static func receive(_ connection: NWConnection) async throws -> Data? {
        try await withCheckedThrowingContinuation { done in
            connection.receive(minimumIncompleteLength: 1, maximumLength: 1 << 20) {
                data, _, _, error in
                if let error { done.resume(throwing: error) } else { done.resume(returning: data) }
            }
        }
    }

    /// The next request of a connection; nil once it has ended.
    private func read(
        _ connection: NWConnection, _ buffer: inout Data
    ) async throws -> Request? {
        let separator = Data("\r\n\r\n".utf8)
        while buffer.range(of: separator) == nil {
            guard let more = try await Self.receive(connection) else { return nil }
            buffer += more
        }
        let end = buffer.range(of: separator)!
        let lines = String(decoding: buffer[..<end.lowerBound], as: UTF8.self)
            .components(separatedBy: "\r\n")
        buffer = Data(buffer[end.upperBound...])
        var headers: [String: String] = [:]
        for line in lines.dropFirst() {
            let parts = line.split(separator: ":", maxSplits: 1)
            headers[parts[0].lowercased()] = parts.count < 2
                ? "" : parts[1].trimmingCharacters(in: .whitespaces)
        }
        let length = headers["content-length"].flatMap { Int($0) } ?? 0
        while buffer.count < length {
            guard let more = try await Self.receive(connection) else { return nil }
            buffer += more
            if pause > .zero { try await Task.sleep(for: pause) }
        }
        let body = Data(buffer.prefix(length))
        buffer = Data(buffer.dropFirst(length))
        let start = lines[0].split(separator: " ")
        let target = start[1].split(separator: "?", maxSplits: 1)
        return Request(
            method: String(start[0]), path: String(target[0]),
            query: target.count > 1 ? String(target[1]) : "", headers: headers, body: body)
    }

    static func httpDate(_ date: Date) -> String {
        let formatter = DateFormatter()
        formatter.locale = Locale(identifier: "en_US_POSIX")
        formatter.timeZone = TimeZone(identifier: "GMT")
        formatter.dateFormat = "EEE, dd MMM yyyy HH:mm:ss 'GMT'"
        return formatter.string(from: date)
    }
}

/// Checks what a store found from the one answer of a server whose clock is ahead so far.
/// - Parameter start: before the request. The time in the answer has whole seconds, and the
///   store doesn't know when during the request it was, which can take long beside other tests.
func expectClockOffset(
    of store: some ObjectStore, serverAhead: TimeInterval, since start: Date,
    sourceLocation: SourceLocation = #_sourceLocation
) async throws {
    let offset = try #require(await store.clockOffset(), sourceLocation: sourceLocation)
    let latest = Date().timeIntervalSince(start) + 1
    let late = Double(offset) / 1_000 + serverAhead
    // The offset is rounded to a millisecond.
    #expect(abs(late) <= latest + 0.001, sourceLocation: sourceLocation)
}

/// A service that stores objects, in front of an `InMemoryObjectStore`.
protocol LocalObjectServer: Sendable {
    associatedtype Store: ObjectStore
    var http: LocalHTTPServer { get }
    var objects: InMemoryObjectStore { get }
    init(pageSize: Int, clockAhead: TimeInterval, pause: Duration) async throws
    /// A store with credentials that are good, for a bucket that may not exist.
    func client(bucket: String) -> Store
    /// An answer in the form that the service gives errors.
    static func error(_ status: Int, _ code: String, _ message: String) -> LocalHTTPServer.Response
}

extension LocalObjectServer {
    typealias Request = LocalHTTPServer.Request
    typealias Response = LocalHTTPServer.Response

    static var bucket: String { "graphs" }

    init(pageSize: Int = 1000, clockAhead: TimeInterval = 0) async throws {
        try await self.init(pageSize: pageSize, clockAhead: clockAhead, pause: .zero)
    }

    var requests: [Request] { http.requests }
    func inject(_ next: LocalHTTPServer.Fault...) { for fault in next { http.inject(fault) } }
    func client() -> Store { client(bucket: Self.bucket) }

    static func error(_ status: Int, _ code: String) -> Response { error(status, code, "") }

    /// The parameters of a request, decoded.
    static func parameters(_ request: Request) -> [String: String] {
        var parameters: [String: String] = [:]
        for part in request.query.split(separator: "&") {
            let pair = part.split(separator: "=", maxSplits: 1, omittingEmptySubsequences: false)
            parameters[String(pair[0])] = pair[1].removingPercentEncoding
        }
        return parameters
    }

    static func escaped(_ text: String) -> String {
        text.replacing("&", with: "&amp;").replacing("<", with: "&lt;")
    }
}
