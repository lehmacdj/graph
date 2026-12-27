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
    /// An `https:` URL of an S3-compatible service or an Azure storage account, or a `file:`
    /// URL of a directory holding buckets (`FileSystemObjectStore`).
    public var endpoint: String
    public var bucket: String
    /// `auto` for R2.
    public var region: String
    public var prefix: String
    /// Since when the user has paused the graph. Absent if it isn't paused.
    public var pausedSince: Date?
    /// The marks of recoveries. Absent if there are none.
    public var recoveries: [RecoveryMark]
    fileprivate var unknown = UnknownFields()

    private enum CodingKeys: CodingKey, CaseIterable {
        case directory, endpoint, bucket, region, prefix, pausedSince, recoveries
    }

    public init(from decoder: any Decoder) throws {
        let fields = try decoder.container(keyedBy: CodingKeys.self)
        directory = try fields.decode(String.self, forKey: .directory)
        endpoint = try fields.decode(String.self, forKey: .endpoint)
        bucket = try fields.decode(String.self, forKey: .bucket)
        region = try fields.decode(String.self, forKey: .region)
        prefix = try fields.decode(String.self, forKey: .prefix)
        pausedSince = try fields.decodeIfPresent(Date.self, forKey: .pausedSince)
        recoveries = try fields.decodeIfPresent([RecoveryMark].self, forKey: .recoveries) ?? []
        unknown = try UnknownFields(of: decoder, besides: CodingKeys.allCases)
        // Everything shows these.
        try remote.checkForSecrets()
    }

    public func encode(to encoder: any Encoder) throws {
        var fields = encoder.container(keyedBy: CodingKeys.self)
        try fields.encode(directory, forKey: .directory)
        try fields.encode(endpoint, forKey: .endpoint)
        try fields.encode(bucket, forKey: .bucket)
        try fields.encode(region, forKey: .region)
        try fields.encode(prefix, forKey: .prefix)
        try fields.encodeIfPresent(pausedSince, forKey: .pausedSince)
        if !recoveries.isEmpty { try fields.encode(recoveries, forKey: .recoveries) }
        try unknown.encode(to: encoder)
    }

    public init(directory: String, _ graph: ConfiguredGraph) {
        self.directory = directory
        endpoint = graph.remote.endpoint
        bucket = graph.remote.bucket
        region = graph.remote.region
        prefix = graph.remote.prefix
        pausedSince = graph.pausedSince?.wholeSeconds
        recoveries = graph.recoveries
    }

    public var remote: RemoteOptions {
        RemoteOptions(endpoint: endpoint, bucket: bucket, prefix: prefix, region: region)
    }

    /// What a recovery reads of it.
    public var graph: ConfiguredGraph {
        ConfiguredGraph(remote: remote, pausedSince: pausedSince, recoveries: recoveries)
    }

    public var isPaused: Bool { graph.isPaused }

    /// Strings are also equal if they only look the same, which is another place in the bucket.
    public static func == (one: GraphConfiguration, other: GraphConfiguration) -> Bool {
        one.directory.utf8.elementsEqual(other.directory.utf8) && one.graph == other.graph
            && one.unknown == other.unknown
    }
}

extension RemoteOptions {
    var bucketID: BucketID { BucketID(endpoint: endpoint, bucket: bucket) }

    /// Whether the endpoint needs credentials (it is not a local directory).
    public var needsCredentials: Bool { !(URL(string: endpoint)?.isFileURL ?? false) }

    /// The storage account that the endpoint is, if it is Azure's. The scheme `azure+http` means
    /// a server on this machine that stands in for it. It is for tests, and in no help.
    var azureEndpoint: URL? {
        guard let url = URL(string: endpoint) else { return nil }
        if AzureObjectStore.isAzure(url) { return url }
        guard url.scheme == "azure+http", url.host() == "127.0.0.1" else { return nil }
        return URL(string: String(endpoint.dropFirst("azure+".count)))
    }

    /// Refuses a SAS where it doesn't belong, also as part of a URL.
    func checkForSecrets() throws {
        guard !endpoint.contains("?"), !bucket.contains("?"),
            ![endpoint, bucket, region, prefix].contains(where: Self.hasSignature)
        else { throw ServiceError.endpointWithQuery }
    }

    /// A signature alone ends with "=".
    private static func hasSignature(_ text: String) -> Bool {
        text.hasSuffix("=") || text.range(of: "sig=", options: .caseInsensitive) != nil
    }

    public func checkEndpoint() throws {
        // First, since other messages show the options.
        try checkForSecrets()
        if let azure = azureEndpoint {
            // The SAS is in the URL, so only the server on this machine goes without encryption.
            guard azure.path().allSatisfy({ $0 == "/" }),
                azure.scheme == "https" || !AzureObjectStore.isAzure(azure)
            else { throw ServiceError.invalidAzureEndpoint }
            // https://learn.microsoft.com/en-us/rest/api/storageservices/naming-and-referencing-containers--blobs--and-metadata
            guard 3...63 ~= bucket.count, bucket.wholeMatch(of: /[a-z0-9]+(-[a-z0-9]+)*/) != nil
            else {
                throw ServiceError.invalidContainerName
            }
            return
        }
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
        if let azure = azureEndpoint {
            return try AzureObjectStore(
                endpoint: azure, container: bucket, credentials: try credentials())
        }
        return S3ObjectStore(
            configuration: S3Configuration(endpoint: url, bucket: bucket, region: region),
            credentials: try credentials())
    }

    /// Whether credentials have an id that has to be asked for. A SAS of Azure has its own.
    public var asksForAccessKeyID: Bool { azureEndpoint == nil }

    /// The credentials that a user has entered, if they can be ones of this bucket.
    /// - Parameter accessKeyID: can be nil if it isn't asked for.
    public func credentials(accessKeyID: String?, secret: String) throws -> S3Credentials {
        let id = accessKeyID?.trimmingCharacters(in: .whitespacesAndNewlines)
        let secret = secret.trimmingCharacters(in: .whitespacesAndNewlines)
        if id?.isEmpty ?? asksForAccessKeyID { throw ServiceError.emptyAccessKeyID }
        guard !secret.isEmpty else { throw ServiceError.emptySecret }
        guard let azure = azureEndpoint else {
            return S3Credentials(accessKeyID: id!, secretAccessKey: secret)
        }
        // A SAS, or the signature of one, whose encoding ends with "=".
        if let id, id.contains(/[&=%?]/) { throw ServiceError.secretAsAccessKeyID }
        let sas = try AzureSAS(secret, endpoint: azure, container: bucket)
        if let id, id != sas.policy { throw AzureSASError.otherPolicy(given: id, found: sas.policy) }
        return S3Credentials(accessKeyID: sas.policy, secretAccessKey: sas.query)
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

    /// The options that name a bucket which a graph's database records. That has no region, so
    /// this takes the one of a graph in the same bucket.
    func remote(_ recorded: SyncRemote) -> RemoteOptions {
        var remote = RemoteOptions(
            endpoint: recorded.endpoint, bucket: recorded.bucket, prefix: recorded.prefix)
        let same = graphs.first { $0.remote.bucketID == remote.bucketID }
        if let same { remote.region = same.region }
        return remote
    }

    /// The buckets of the graphs that need credentials.
    var bucketsWithCredentials: [BucketID] {
        Set(graphs.map(\.remote).filter(\.needsCredentials).map(\.bucketID))
            .sorted { $0.account < $1.account }
    }

    /// The entry of the graph in `directory`, however the entry spells it. Of several, the
    /// first one counts, as for the service.
    public func graph(directory: String) -> GraphConfiguration? {
        index(of: directory).map { graphs[$0] }
    }

    private func index(of directory: String) -> Int? {
        let place = FileID(directory)
        return graphs.firstIndex {
            $0.directory == directory || place != nil && FileID($0.directory) == place
        }
    }

    /// Adds an entry, or replaces whatever there is for the same directory, but for the
    /// fields there that this version doesn't know.
    public mutating func set(_ graph: GraphConfiguration) {
        var graph = graph
        let place = FileID(graph.directory)
        func isOther(_ entry: GraphConfiguration) -> Bool {
            entry.directory != graph.directory
                && (place == nil || FileID(entry.directory) != place)
        }
        for old in graphs where !isOther(old) { graph.unknown.add(old.unknown) }
        let i = index(of: graph.directory) ?? graphs.endIndex
        graphs = graphs[..<i].filter(isOther) + [graph] + graphs[i...].filter(isOther)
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
    /// Called when a change has waited a second for another program's.
    public var onWait: @Sendable () -> Void = {}
    /// The file names graphs inside of this directory relative to it, for one whose path can
    /// change. Everybody else sees whole paths.
    private let base: String?
    private var file: LockedFile<ServiceConfiguration> {
        LockedFile(url: url, empty: ServiceConfiguration(), onWait: onWait)
    }

    public init(url: URL = defaultURL, base: URL? = nil) {
        self.url = url
        self.base = base.map { realPath($0.path) }
    }

    /// The entry's directory as the file has it.
    func stored(_ directory: String) -> String {
        guard let base, directory.hasPrefix(base + "/") else { return directory }
        return String(directory.dropFirst(base.count + 1))
    }

    private func mapped(
        _ configuration: ServiceConfiguration, _ path: (String) -> String
    ) -> ServiceConfiguration {
        var configuration = configuration
        for i in configuration.graphs.indices {
            configuration.graphs[i].directory = path(configuration.graphs[i].directory)
        }
        return configuration
    }

    private func whole(_ stored: ServiceConfiguration) -> ServiceConfiguration {
        guard let base else { return stored }
        return mapped(stored) { $0.hasPrefix("/") ? $0 : "\(base)/\($0)" }
    }

    /// Empty if there is no file.
    public func load() throws -> ServiceConfiguration { whole(try file.load()) }

    /// Changes what the file holds now, and tells the service.
    @discardableResult
    public func change<T>(_ body: (inout ServiceConfiguration) throws -> T) throws -> T {
        let result = try file.change { stored in
            var configuration = whole(stored)
            let result = try body(&configuration)
            stored = mapped(configuration, self.stored)
            return result
        }
        DarwinNotification.post(Self.changedNotification)
        return result
    }

    /// The same for what takes a while (`LockedFile.change`).
    func change<T>(_ body: (inout ServiceConfiguration) async throws -> T) async throws -> T {
        let result = try await file.change { stored in
            var configuration = whole(stored)
            let result = try await body(&configuration)
            stored = mapped(configuration, self.stored)
            return result
        }
        DarwinNotification.post(Self.changedNotification)
        return result
    }

    /// The entry of the graph in this directory.
    public func entry(directory: String) -> any GraphEntry {
        FileGraphEntry(file: self, directory: directory)
    }
}

private struct FileGraphEntry: GraphEntry {
    let file: ConfigurationFile
    let directory: String

    func read() throws -> ConfiguredGraph? { try file.load().graph(directory: directory)?.graph }

    func change<T: Sendable>(
        _ body: @Sendable (inout ConfiguredGraph?) throws -> T
    ) throws -> T {
        try file.change {
            let old = $0.graph(directory: directory)?.graph
            var graph = old
            let result = try body(&graph)
            if let graph, graph != old { $0.set(GraphConfiguration(directory: directory, graph)) }
            return result
        }
    }
}

/// An absolute path for one given on the command line. It keeps `..`, since only the file
/// system knows where that leads after a symbolic link.
func absolutePath(_ path: String, relativeTo base: URL) -> String {
    let expanded = (path as NSString).expandingTildeInPath
    return expanded.hasPrefix("/") ? expanded : "\(base.path)/\(expanded)"
}

/// An absolute path with symbolic links, `.` and `..` resolved, and spelled as the file
/// system has it. Names of what isn't there yet stay as they are given.
func realPath(_ path: String) -> String {
    (path as NSString).pathComponents.reduce("/") { place, name in
        switch name {
        case "/", ".": return place
        case "..": return (place as NSString).deletingLastPathComponent
        default:
            let next = (place as NSString).appendingPathComponent(name)
            guard let found = realpath(next, nil) else { return next }
            defer { free(found) }
            return String(cString: found)
        }
    }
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
