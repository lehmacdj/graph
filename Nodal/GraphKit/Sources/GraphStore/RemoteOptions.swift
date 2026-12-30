/// Where a graph syncs, as a configuration entry names it and as given on the
/// command line: `--endpoint`, `--bucket`, `--prefix` and optionally `--region`.
public struct RemoteOptions: Codable, Sendable, Hashable {
    public var endpoint: String
    public var bucket: String
    public var prefix: String
    public var region: String

    public init(endpoint: String, bucket: String, prefix: String, region: String = "auto") {
        self.endpoint = endpoint
        self.bucket = bucket
        self.prefix = prefix
        self.region = region
    }

    /// By the bytes, as object storage compares names. Strings are also equal if
    /// they only look the same.
    public static func == (one: RemoteOptions, other: RemoteOptions) -> Bool {
        one.parts.map { Array($0.utf8) } == other.parts.map { Array($0.utf8) }
    }

    public func hash(into hasher: inout Hasher) { hasher.combine(parts.map { Array($0.utf8) }) }

    private var parts: [String] { [endpoint, bucket, prefix, region] }
}
