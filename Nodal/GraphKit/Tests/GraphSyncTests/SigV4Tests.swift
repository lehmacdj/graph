import Foundation
@testable import GraphSync
import Testing

/// One case of the AWS SigV4 test suite (Resources/sigv4).
struct SigV4Case: CustomTestStringConvertible, Sendable {
    struct Context: Decodable {
        struct Credentials: Decodable {
            let access_key_id: String
            let secret_access_key: String
            let token: String?
        }
        let credentials: Credentials
        let normalize: Bool
        let region: String
        let service: String
        let sign_body: Bool
        let timestamp: String
        let omit_session_token: Bool?
    }

    let name: String
    let directory: URL

    var testDescription: String { name }

    static var all: [SigV4Case] {
        let root = Bundle.module.url(forResource: "sigv4", withExtension: nil, subdirectory: "Resources")!
        let names = try! FileManager.default.contentsOfDirectory(atPath: root.path)
            .filter { !$0.contains(".") && $0 != "LICENSE" && $0 != "NOTICE" }
            .sorted()
        return names.map { SigV4Case(name: $0, directory: root.appending(path: $0)) }
    }

    func file(_ name: String) throws -> String {
        try String(contentsOf: directory.appending(path: name), encoding: .utf8)
    }

    /// Parses `request.txt`: request line, headers (with folded
    /// continuation lines), blank line, body.
    func request() throws -> (SigV4Signer.Request, body: Data) {
        let text = try file("request.txt")
        var lines = text.components(separatedBy: "\n")
        let requestLine = lines.removeFirst()
        let method = String(requestLine.prefix { $0 != " " })
        var target = requestLine.dropFirst(method.count + 1)
        if let range = target.range(of: " HTTP/1.1", options: .backwards) {
            target = target[..<range.lowerBound]
        }
        var path = String(target)
        var query: [(String, String)] = []
        if let q = path.firstIndex(of: "?") {
            for part in path[path.index(after: q)...].split(separator: "&") {
                let pieces = part.split(separator: "=", maxSplits: 1, omittingEmptySubsequences: false)
                let key = String(pieces[0]).removingPercentEncoding!
                let value = pieces.count > 1 ? String(pieces[1]).removingPercentEncoding! : ""
                query.append((key, value))
            }
            path = String(path[..<q])
        }
        var headers: [(String, String)] = []
        while let line = lines.first, !line.isEmpty {
            lines.removeFirst()
            if line.first == " " || line.first == "\t", let last = headers.popLast() {
                headers.append((last.0, last.1 + " " + line))
            } else if let colon = line.firstIndex(of: ":") {
                headers.append((String(line[..<colon]), String(line[line.index(after: colon)...])))
            }
        }
        let body = Data(lines.dropFirst().joined(separator: "\n").utf8)
        return (
            SigV4Signer.Request(
                method: method, path: path, query: query, headers: headers,
                payloadHash: SigV4Signer.sha256Hex(body)),
            body
        )
    }
}

@Suite struct SigV4Tests {
    @Test(arguments: SigV4Case.all)
    func awsTestSuite(_ testCase: SigV4Case) throws {
        let context = try JSONDecoder().decode(
            SigV4Case.Context.self, from: Data(testCase.file("context.json").utf8))
        let (request, _) = try testCase.request()
        let token = context.omit_session_token == true ? nil : context.credentials.token
        let signer = SigV4Signer(
            credentials: S3Credentials(
                accessKeyID: context.credentials.access_key_id,
                secretAccessKey: context.credentials.secret_access_key,
                sessionToken: token),
            region: context.region, service: context.service)
        let date = try #require(ISO8601DateFormatter().date(from: context.timestamp))
        let signature = signer.sign(
            request, date: date, addContentHashHeader: context.sign_body,
            normalizePath: context.normalize)
        #expect(signature.canonicalRequest == (try testCase.file("header-canonical-request.txt")))
        #expect(signature.stringToSign == (try testCase.file("header-string-to-sign.txt")))
        #expect(signature.signature == (try testCase.file("header-signature.txt")))
    }

    @Test func suiteIsComplete() {
        #expect(SigV4Case.all.count == 38)
    }

    static let s3Example = SigV4Signer(
        credentials: S3Credentials(
            accessKeyID: "AKIAIOSFODNN7EXAMPLE",
            secretAccessKey: "wJalrXUtnFEMI/K7MDENG/bPxRfiCYEXAMPLEKEY"),
        region: "us-east-1")
    static let s3ExampleDate = Date(timeIntervalSince1970: 1_369_353_600)  // 2013-05-24

    /// "Example: GET Object" from the S3 SigV4 header-signing documentation.
    @Test func s3DocumentationGetObject() {
        let signature = Self.s3Example.sign(
            .init(
                method: "GET", path: "/test.txt",
                headers: [("Host", "examplebucket.s3.amazonaws.com"), ("Range", "bytes=0-9")],
                payloadHash: SigV4Signer.sha256Hex(Data())),
            date: Self.s3ExampleDate)
        #expect(signature.signature
            == "f0e8bdb87c964420e857bd35b5d6ed310bd44f0170aba48dd91039c6036bdb41")
    }

    /// "Example: GET Bucket (List Objects)" from the same documentation.
    @Test func s3DocumentationListObjects() {
        let signature = Self.s3Example.sign(
            .init(
                method: "GET", path: "/", query: [("max-keys", "2"), ("prefix", "J")],
                headers: [("Host", "examplebucket.s3.amazonaws.com")],
                payloadHash: SigV4Signer.sha256Hex(Data())),
            date: Self.s3ExampleDate)
        #expect(signature.signature
            == "34b48302e7b5fa45bde8084f4b7868a86f0a534bc59db6670ed5711ef69dc6f7")
    }
}
