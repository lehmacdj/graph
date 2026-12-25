import Darwin
import Foundation
import GraphLogStore
import GraphStore
import GraphSync

/// One graph of the configuration
/// (docs/storage-sync-next/commands-and-configuration.md, Sync configuration).
public struct GraphConfiguration: Codable, Sendable, Equatable {
    /// The graph directory, as `realPath` has it. An entry made by hand can spell it otherwise.
    public var directory: String
    /// An `https:` URL of an S3-compatible service, or a `file:` URL of a
    /// directory holding buckets (`FileSystemObjectStore`).
    public var endpoint: String
    public var bucket: String
    /// `auto` for R2.
    public var region: String
    public var prefix: String
    /// Since when no engine syncs the graph. Absent if it isn't paused.
    public var pausedSince: Date?
    fileprivate var unknown = UnknownFields()

    private enum CodingKeys: CodingKey, CaseIterable {
        case directory, endpoint, bucket, region, prefix, pausedSince
    }

    public init(from decoder: any Decoder) throws {
        let fields = try decoder.container(keyedBy: CodingKeys.self)
        directory = try fields.decode(String.self, forKey: .directory)
        endpoint = try fields.decode(String.self, forKey: .endpoint)
        bucket = try fields.decode(String.self, forKey: .bucket)
        region = try fields.decode(String.self, forKey: .region)
        prefix = try fields.decode(String.self, forKey: .prefix)
        pausedSince = try fields.decodeIfPresent(Date.self, forKey: .pausedSince)
        unknown = try UnknownFields(of: decoder, besides: CodingKeys.allCases)
    }

    public func encode(to encoder: any Encoder) throws {
        var fields = encoder.container(keyedBy: CodingKeys.self)
        try fields.encode(directory, forKey: .directory)
        try fields.encode(endpoint, forKey: .endpoint)
        try fields.encode(bucket, forKey: .bucket)
        try fields.encode(region, forKey: .region)
        try fields.encode(prefix, forKey: .prefix)
        try fields.encodeIfPresent(pausedSince, forKey: .pausedSince)
        try unknown.encode(to: encoder)
    }

    public init(directory: String, _ graph: ConfiguredGraph) {
        self.directory = directory
        endpoint = graph.remote.endpoint
        bucket = graph.remote.bucket
        region = graph.remote.region
        prefix = graph.remote.prefix
        // The file has whole seconds.
        pausedSince = graph.pausedSince.map {
            Date(timeIntervalSince1970: $0.timeIntervalSince1970.rounded(.down))
        }
    }

    public var remote: RemoteOptions {
        RemoteOptions(endpoint: endpoint, bucket: bucket, prefix: prefix, region: region)
    }

    /// What a recovery reads of it.
    public var graph: ConfiguredGraph { ConfiguredGraph(remote: remote, pausedSince: pausedSince) }

    public var isPaused: Bool { pausedSince != nil }

    /// Strings are also equal if they only look the same, which is another place in the bucket.
    public static func == (one: GraphConfiguration, other: GraphConfiguration) -> Bool {
        one.directory.utf8.elementsEqual(other.directory.utf8) && one.graph == other.graph
            && one.unknown == other.unknown
    }
}

extension RemoteOptions {
    var bucketID: BucketID { BucketID(endpoint: endpoint, bucket: bucket) }

    /// Whether the endpoint needs credentials (it is not a local directory).
    var needsCredentials: Bool { !(URL(string: endpoint)?.isFileURL ?? false) }

    func checkEndpoint() throws {
        guard let scheme = URL(string: endpoint)?.scheme?.lowercased(),
            ["https", "http", "file"].contains(scheme)
        else { throw ServiceError.invalidEndpoint(endpoint) }
    }

    /// The bucket that this names. `credentials` is called only if it needs them.
    public func objectStore(
        credentials: () throws -> S3Credentials
    ) throws -> any ObjectStore {
        try checkEndpoint()
        let url = URL(string: endpoint)!
        if !needsCredentials { return FileSystemObjectStore(directory: url.appending(path: bucket)) }
        return S3ObjectStore(
            configuration: S3Configuration(endpoint: url, bucket: bucket, region: region),
            credentials: try credentials())
    }

    /// The options that name it on a command line.
    var arguments: String {
        var words = ["--endpoint", endpoint, "--bucket", bucket, "--prefix", prefix]
        if region != "auto" { words += ["--region", region] }
        return words.map(shellQuoted).joined(separator: " ")
    }
}

/// The service's configuration: the graphs that it syncs.
public struct ServiceConfiguration: Codable, Sendable, Equatable {
    public var graphs: [GraphConfiguration]

    private var unknown = UnknownFields()

    private enum CodingKeys: CodingKey, CaseIterable { case graphs }

    public init(graphs: [GraphConfiguration] = []) {
        self.graphs = graphs
    }

    public init(from decoder: any Decoder) throws {
        graphs = try decoder.container(keyedBy: CodingKeys.self).decode(
            [GraphConfiguration].self, forKey: .graphs)
        unknown = try UnknownFields(of: decoder, besides: CodingKeys.allCases)
    }

    public func encode(to encoder: any Encoder) throws {
        var fields = encoder.container(keyedBy: CodingKeys.self)
        try fields.encode(graphs, forKey: .graphs)
        try unknown.encode(to: encoder)
    }

    /// The buckets of the graphs that need credentials.
    var bucketsWithCredentials: [BucketID] {
        Set(graphs.map(\.remote).filter(\.needsCredentials).map(\.bucketID))
            .sorted { $0.account < $1.account }
    }

    /// The entry of the graph in `directory`, however the entry spells it.
    public func graph(directory: String) -> GraphConfiguration? {
        index(of: directory).map { graphs[$0] }
    }

    private func index(of directory: String) -> Int? {
        let place = DirectoryID(directory)
        return graphs.firstIndex { $0.directory == directory }
            ?? graphs.firstIndex { place != nil && DirectoryID($0.directory) == place }
    }

    /// Adds an entry, or replaces whatever there is for the same directory, but for the
    /// fields there that this version doesn't know.
    public mutating func set(_ graph: GraphConfiguration) {
        var graph = graph
        let place = DirectoryID(graph.directory)
        func isOther(_ entry: GraphConfiguration) -> Bool {
            entry.directory != graph.directory
                && (place == nil || DirectoryID(entry.directory) != place)
        }
        for old in graphs where !isOther(old) { graph.unknown.add(old.unknown) }
        let i = index(of: graph.directory) ?? graphs.endIndex
        graphs = graphs[..<i].filter(isOther) + [graph] + graphs[i...].filter(isOther)
    }
}

/// Which directory is at a path, whatever its name.
struct DirectoryID: Hashable {
    private let device: dev_t
    private let file: ino_t

    /// Nil if nothing is there.
    init?(_ path: String) {
        var status = stat()
        guard stat(path, &status) == 0 else { return nil }
        (device, file) = (status.st_dev, status.st_ino)
    }
}

/// The file that holds the configuration.
public struct ConfigurationFile: Sendable {
    /// The Darwin notification that every program posts after changing the
    /// configuration or the credentials; the service then reads both again.
    public static let changedNotification = "io.github.lehmacdj.graph-syncd.configuration-changed"

    /// `~/Library/Application Support/graph-syncd/config.json`.
    public static var defaultURL: URL {
        URL.applicationSupportDirectory.appending(path: "graph-syncd/config.json")
    }

    public let url: URL
    private var file: LockedFile<ServiceConfiguration> {
        LockedFile(url: url, empty: ServiceConfiguration())
    }

    public init(url: URL = defaultURL) {
        self.url = url
    }

    /// Empty if there is no file.
    public func load() throws -> ServiceConfiguration { try file.load() }

    /// Changes what the file holds now, and tells the service.
    @discardableResult
    public func change<T>(_ body: (inout ServiceConfiguration) throws -> T) throws -> T {
        let result = try file.change(body)
        DarwinNotification.post(Self.changedNotification)
        return result
    }

    /// The same for what takes a while (`LockedFile.change`).
    func change<T>(_ body: (inout ServiceConfiguration) async throws -> T) async throws -> T {
        let result = try await file.change(body)
        DarwinNotification.post(Self.changedNotification)
        return result
    }

    /// The entry of the graph in this directory, for one command.
    public func entry(directory: String) -> any GraphEntry {
        FileGraphEntry(file: self, directory: directory)
    }
}

/// Recoveries read an entry and write it whole later. So this refuses to write over what
/// another program has written since it last read or wrote the entry.
private actor FileGraphEntry: GraphEntry {
    private let file: ConfigurationFile
    private let directory: String
    /// Nil before the first use.
    private var known: GraphConfiguration??

    init(file: ConfigurationFile, directory: String) {
        self.file = file
        self.directory = directory
    }

    func read() throws -> ConfiguredGraph? {
        let entry = try file.load().graph(directory: directory)
        known = .some(entry)
        return entry?.graph
    }

    func write(_ entry: ConfiguredGraph) throws {
        known = .some(try file.change {
            if let known, known != $0.graph(directory: directory) {
                throw ServiceError.configurationChanged(directory)
            }
            $0.set(GraphConfiguration(directory: directory, entry))
            return $0.graph(directory: directory)
        })
    }
}

/// An absolute, standardized path for a directory given on the command line. It doesn't depend
/// on what is there: `standardizedFileURL` leaves out `/private` only once the directory exists.
func absolutePath(_ path: String, relativeTo base: URL) -> String {
    let expanded = (path as NSString).expandingTildeInPath
    let url = expanded.hasPrefix("/")
        ? URL(filePath: expanded, directoryHint: .isDirectory)
        : base.appending(path: expanded, directoryHint: .isDirectory)
    var standardized = url.standardized.path(percentEncoded: false)
    while standardized.count > 1 && standardized.hasSuffix("/") { standardized.removeLast() }
    return standardized
}

/// The path with symbolic links resolved, and spelled as the file system has it. What isn't
/// there yet stays as it is given.
func realPath(_ path: String) -> String {
    if let found = realpath(path, nil) {
        defer { free(found) }
        return String(cString: found)
    }
    let url = URL(filePath: path, directoryHint: .notDirectory)
    if url.pathComponents.count < 2 { return path }
    return URL(filePath: realPath(url.deletingLastPathComponent().path), directoryHint: .isDirectory)
        .appending(path: url.lastPathComponent, directoryHint: .notDirectory).path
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
