import Foundation
import GraphStore
import GraphSync

/// Where one graph syncs (docs/storage-sync.md at 809106c0, Sync configuration).
public struct GraphConfiguration: Codable, Sendable, Equatable {
    /// The graph directory, absolute.
    public var directory: String
    /// An `https:` URL of an S3-compatible service, or a `file:` URL of a
    /// directory holding buckets (`FileSystemObjectStore`).
    public var endpoint: String
    public var bucket: String
    /// `auto` for R2.
    public var region: String
    public var prefix: String
    /// Set by a recovery while it runs (docs/storage-sync.md at 809106c0, Running a
    /// recovery): the service doesn't sync a paused graph. Absent in the
    /// file when false, and older files read as not paused.
    public var paused: Bool

    public init(
        directory: String, endpoint: String, bucket: String, region: String, prefix: String,
        paused: Bool = false
    ) {
        self.directory = directory
        self.endpoint = endpoint
        self.bucket = bucket
        self.region = region
        self.prefix = prefix
        self.paused = paused
    }

    private enum CodingKeys: String, CodingKey {
        case directory, endpoint, bucket, region, prefix, paused
    }

    public init(from decoder: any Decoder) throws {
        let container = try decoder.container(keyedBy: CodingKeys.self)
        directory = try container.decode(String.self, forKey: .directory)
        endpoint = try container.decode(String.self, forKey: .endpoint)
        bucket = try container.decode(String.self, forKey: .bucket)
        region = try container.decode(String.self, forKey: .region)
        prefix = try container.decode(String.self, forKey: .prefix)
        paused = try container.decodeIfPresent(Bool.self, forKey: .paused) ?? false
    }

    public func encode(to encoder: any Encoder) throws {
        var container = encoder.container(keyedBy: CodingKeys.self)
        try container.encode(directory, forKey: .directory)
        try container.encode(endpoint, forKey: .endpoint)
        try container.encode(bucket, forKey: .bucket)
        try container.encode(region, forKey: .region)
        try container.encode(prefix, forKey: .prefix)
        if paused { try container.encode(true, forKey: .paused) }
    }

    /// The remote, for messages.
    public var remoteDescription: String {
        "\(endpoint) bucket \(bucket) prefix \(prefix)"
            + (region == "auto" ? "" : " region \(region)")
    }

    /// The same entry, paused or not.
    public func with(paused: Bool) -> GraphConfiguration {
        var copy = self
        copy.paused = paused
        return copy
    }

    /// The command-line options naming this remote.
    public var remoteOptions: RemoteOptions {
        RemoteOptions(endpoint: endpoint, bucket: bucket, prefix: prefix, region: region)
    }

    public var directoryURL: URL { URL(filePath: directory, directoryHint: .isDirectory) }

    /// Whether the endpoint needs credentials (it is not a local directory).
    public var needsCredentials: Bool { !(URL(string: endpoint)?.isFileURL ?? false) }

    /// The object store this configuration names. `credentials` is called
    /// only for endpoints that need them.
    public func objectStore(
        credentials: () throws -> S3Credentials
    ) throws -> any ObjectStore {
        guard let url = URL(string: endpoint), let scheme = url.scheme?.lowercased() else {
            throw ServiceError.invalidEndpoint(endpoint)
        }
        switch scheme {
        case "file":
            return FileSystemObjectStore(directory: url.appending(path: bucket))
        case "https", "http":
            return S3ObjectStore(
                configuration: S3Configuration(endpoint: url, bucket: bucket, region: region),
                credentials: try credentials())
        default:
            throw ServiceError.invalidEndpoint(endpoint)
        }
    }
}

/// The service's configuration file: the graphs it syncs.
public struct ServiceConfiguration: Codable, Sendable, Equatable {
    public var graphs: [GraphConfiguration]

    public init(graphs: [GraphConfiguration] = []) {
        self.graphs = graphs
    }

    /// The Darwin notification that every program posts after changing the
    /// configuration or the credentials; the service then reads both again.
    public static let changedNotification = "io.github.lehmacdj.graph-syncd.configuration-changed"

    /// `~/Library/Application Support/graph-syncd/config.json`.
    public static var defaultURL: URL {
        URL.applicationSupportDirectory.appending(path: "graph-syncd/config.json")
    }

    /// The configuration at `url`; empty if there is no file.
    public static func load(from url: URL) throws -> ServiceConfiguration {
        let data: Data
        do {
            data = try Data(contentsOf: url)
        } catch let error as CocoaError where error.code == .fileReadNoSuchFile {
            return ServiceConfiguration()
        } catch {
            throw ServiceError.configuration(path: url.path, reason: describe(error))
        }
        do {
            return try JSONDecoder().decode(ServiceConfiguration.self, from: data)
        } catch {
            throw ServiceError.configuration(path: url.path, reason: describe(error))
        }
    }

    public func save(to url: URL) throws {
        let encoder = JSONEncoder()
        encoder.outputFormatting = [.prettyPrinted, .sortedKeys, .withoutEscapingSlashes]
        do {
            try FileManager.default.createDirectory(
                at: url.deletingLastPathComponent(), withIntermediateDirectories: true)
            try encoder.encode(self).write(to: url, options: .atomic)
        } catch {
            throw ServiceError.configuration(path: url.path, reason: describe(error))
        }
    }

    /// Adds a graph, replacing an earlier entry for the same directory.
    public mutating func add(_ graph: GraphConfiguration) {
        graphs.removeAll { $0.directory == graph.directory }
        graphs.append(graph)
    }

    /// The entry of the graph in `directory`.
    public func graph(directory: String) -> GraphConfiguration? {
        graphs.first { $0.directory == directory }
    }

    /// Removes the graph in `directory`; false if it was not configured.
    public mutating func remove(directory: String) -> Bool {
        let before = graphs.count
        graphs.removeAll { $0.directory == directory }
        return graphs.count != before
    }
}

/// An absolute, standardized path for a directory given on the command line.
func absolutePath(_ path: String, relativeTo base: URL) -> String {
    let expanded = (path as NSString).expandingTildeInPath
    let url = expanded.hasPrefix("/")
        ? URL(filePath: expanded, directoryHint: .isDirectory)
        : base.appending(path: expanded, directoryHint: .isDirectory)
    var standardized = url.standardizedFileURL.path(percentEncoded: false)
    while standardized.count > 1 && standardized.hasSuffix("/") { standardized.removeLast() }
    return standardized
}

/// A readable description of an error, keeping its domain and code.
func describe(_ error: any Error) -> String {
    // GraphKit's own errors describe themselves, codes included.
    if let described = error as? any LocalizedError & CustomStringConvertible {
        return described.description
    }
    let ns = error as NSError
    if let decoding = error as? DecodingError {
        return "invalid JSON: \(decodingContext(decoding)) (\(ns.domain) \(ns.code))"
    }
    var text = ns.localizedDescription
    if let underlying = ns.userInfo[NSUnderlyingErrorKey] as? NSError {
        text += ": \(underlying.localizedDescription) (\(underlying.domain) \(underlying.code))"
    }
    return text + " (\(ns.domain) \(ns.code))"
}

private func decodingContext(_ error: DecodingError) -> String {
    let context: DecodingError.Context
    switch error {
    case .typeMismatch(_, let c), .valueNotFound(_, let c), .keyNotFound(_, let c),
        .dataCorrupted(let c):
        context = c
    @unknown default:
        return String(describing: error)
    }
    let path = context.codingPath.map { $0.intValue.map(String.init) ?? $0.stringValue }
        .joined(separator: ".")
    return path.isEmpty ? context.debugDescription : "\(path): \(context.debugDescription)"
}
