import CryptoKit
import Foundation

/// The credentials of a bucket, supplied by the caller (the Keychain wiring is the
/// app's and the service's). On Azure, the secret is an `AzureSAS`, and the id its policy.
public struct S3Credentials: Sendable, Equatable {
    public var accessKeyID: String
    public var secretAccessKey: String
    public var sessionToken: String?

    public init(accessKeyID: String, secretAccessKey: String, sessionToken: String? = nil) {
        self.accessKeyID = accessKeyID
        self.secretAccessKey = secretAccessKey
        self.sessionToken = sessionToken
    }
}

/// Without the secret, wherever they are printed.
extension S3Credentials: CustomStringConvertible, CustomReflectable {
    public var description: String { "credentials \(accessKeyID)" }
    public var customMirror: Mirror { Mirror(self, children: ["accessKeyID": accessKeyID]) }
}

/// AWS Signature Version 4 (header-based), as used by S3 and R2.
public struct SigV4Signer: Sendable {
    public var credentials: S3Credentials
    /// `auto` for Cloudflare R2.
    public var region: String
    public var service: String

    public init(credentials: S3Credentials, region: String, service: String = "s3") {
        self.credentials = credentials
        self.region = region
        self.service = service
    }

    public struct Request: Sendable {
        public var method: String
        /// The path, not percent-encoded.
        public var path: String
        /// Query parameters, not percent-encoded.
        public var query: [(String, String)]
        /// Headers to sign (must include `host`).
        public var headers: [(String, String)]
        /// Lowercase hex SHA-256 of the body.
        public var payloadHash: String

        public init(
            method: String, path: String, query: [(String, String)] = [],
            headers: [(String, String)], payloadHash: String
        ) {
            self.method = method
            self.path = path
            self.query = query
            self.headers = headers
            self.payloadHash = payloadHash
        }
    }

    public struct Signature: Sendable {
        public var canonicalRequest: String
        public var stringToSign: String
        public var signature: String
        /// Headers to add to the request, including `Authorization`.
        public var headers: [(String, String)]
    }

    /// Signs a request.
    /// - Parameters:
    ///   - addContentHashHeader: send `x-amz-content-sha256` (S3 requires it).
    ///   - normalizePath: remove dot segments and repeated slashes, as for
    ///     most AWS services; S3 does not normalize.
    public func sign(
        _ request: Request, date: Date, addContentHashHeader: Bool = true,
        normalizePath: Bool = false
    ) -> Signature {
        let amzDate = Self.amzDate(date)
        let day = String(amzDate.prefix(8))
        var added: [(String, String)] = [("X-Amz-Date", amzDate)]
        if addContentHashHeader { added.append(("X-Amz-Content-Sha256", request.payloadHash)) }
        if let token = credentials.sessionToken { added.append(("X-Amz-Security-Token", token)) }

        // Canonical headers: lowercase names, sorted; values trimmed with
        // inner runs of spaces collapsed; repeated names joined with commas.
        var grouped: [String: [String]] = [:]
        for (name, value) in request.headers + added {
            grouped[name.lowercased(), default: []].append(Self.canonicalHeaderValue(value))
        }
        let names = grouped.keys.sorted()
        let canonicalHeaders = names.map { "\($0):\(grouped[$0]!.joined(separator: ","))\n" }
            .joined()
        let signedHeaders = names.joined(separator: ";")

        let path = normalizePath ? Self.normalized(request.path) : request.path
        let canonicalRequest = [
            request.method,
            Self.encodePath(path),
            Self.canonicalQuery(request.query),
            canonicalHeaders,
            signedHeaders,
            request.payloadHash,
        ].joined(separator: "\n")

        let scope = "\(day)/\(region)/\(service)/aws4_request"
        let stringToSign = [
            "AWS4-HMAC-SHA256", amzDate, scope, Self.sha256Hex(Data(canonicalRequest.utf8)),
        ].joined(separator: "\n")

        var key = SymmetricKey(data: Data("AWS4\(credentials.secretAccessKey)".utf8))
        for part in [day, region, service, "aws4_request"] {
            key = SymmetricKey(data: Data(HMAC<SHA256>.authenticationCode(
                for: Data(part.utf8), using: key)))
        }
        let signature = Data(HMAC<SHA256>.authenticationCode(
            for: Data(stringToSign.utf8), using: key)).hexString

        added.append((
            "Authorization",
            "AWS4-HMAC-SHA256 Credential=\(credentials.accessKeyID)/\(scope), "
                + "SignedHeaders=\(signedHeaders), Signature=\(signature)"))
        return Signature(
            canonicalRequest: canonicalRequest, stringToSign: stringToSign,
            signature: signature, headers: added)
    }

    // MARK: Canonical forms

    /// `yyyyMMdd'T'HHmmss'Z'` in UTC.
    static func amzDate(_ date: Date) -> String {
        var seconds = time_t(date.timeIntervalSince1970.rounded(.down))
        var parts = tm()
        gmtime_r(&seconds, &parts)
        return String(
            format: "%04d%02d%02dT%02d%02d%02dZ", parts.tm_year + 1900, parts.tm_mon + 1,
            parts.tm_mday, parts.tm_hour, parts.tm_min, parts.tm_sec)
    }

    public static func sha256Hex(_ data: Data) -> String {
        Data(SHA256.hash(data: data)).hexString
    }

    /// RFC 3986 percent-encoding of everything but unreserved characters
    /// (and `/` when `keepSlash`).
    public static func percentEncode(_ s: String, keepSlash: Bool) -> String {
        var out = ""
        for byte in s.utf8 {
            switch byte {
            case UInt8(ascii: "A")...UInt8(ascii: "Z"), UInt8(ascii: "a")...UInt8(ascii: "z"),
                UInt8(ascii: "0")...UInt8(ascii: "9"), UInt8(ascii: "-"), UInt8(ascii: "."),
                UInt8(ascii: "_"), UInt8(ascii: "~"):
                out.unicodeScalars.append(UnicodeScalar(byte))
            case UInt8(ascii: "/") where keepSlash:
                out.append("/")
            default:
                out += String(format: "%%%02X", byte)
            }
        }
        return out
    }

    public static func encodePath(_ path: String) -> String {
        let encoded = percentEncode(path, keepSlash: true)
        return encoded.isEmpty ? "/" : encoded
    }

    public static func canonicalQuery(_ query: [(String, String)]) -> String {
        query.map { (percentEncode($0.0, keepSlash: false), percentEncode($0.1, keepSlash: false)) }
            .sorted { ($0.0, $0.1) < ($1.0, $1.1) }
            .map { "\($0.0)=\($0.1)" }
            .joined(separator: "&")
    }

    static func canonicalHeaderValue(_ value: String) -> String {
        value.split(whereSeparator: { $0 == " " || $0 == "\t" || $0 == "\n" || $0 == "\r" })
            .joined(separator: " ")
    }

    /// Removes `.` and `..` segments and empty segments, keeping a trailing
    /// slash.
    static func normalized(_ path: String) -> String {
        var segments: [Substring] = []
        for segment in path.split(separator: "/", omittingEmptySubsequences: true) {
            switch segment {
            case ".": continue
            case "..": _ = segments.popLast()
            default: segments.append(segment)
            }
        }
        var result = "/" + segments.joined(separator: "/")
        let last = path.split(separator: "/", omittingEmptySubsequences: false).last
        if path.hasSuffix("/") && !segments.isEmpty && last != ".." && last != "." {
            result += "/"
        }
        return result
    }
}
