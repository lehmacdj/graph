/// Where a graph syncs, as a configuration entry names it and as given on the
/// command line: `--endpoint`, `--bucket`, `--prefix` and optionally `--region`.
/// `sync_state.merge_remote` holds it as JSON.
public struct RemoteOptions: Codable, Sendable, Equatable {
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
}
