import Darwin
import Foundation
import GraphLogStore
import GraphStore
import GraphSync

/// One graph of the configuration
/// (docs/storage-sync/commands-and-configuration.md, Sync configuration).
public struct GraphConfiguration: Codable, Sendable, Equatable {
    /// The graph directory, as `realPath` has it. An entry made by hand can spell it otherwise.
    public var directory: String
    /// The graph that the directory syncs with, in `graph` of the file.
    public var graphID: GraphID
    /// An `https:` URL of an S3-compatible service or an Azure storage account, or a `file:`
    /// URL of a directory holding buckets (`FileSystemObjectStore`).
    public var endpoint: String
    public var bucket: String
    /// `auto` for R2.
    public var region: String
    public var prefix: String
    /// Absent unless a move or a merge waits.
    public var origin: GraphOrigin?
    /// Since when the user has paused the graph. Absent if it isn't paused.
    public var pausedSince: Date?
    /// The marks of recoveries. Absent if there are none.
    public var recoveries: [RecoveryMark]
    fileprivate var unknown = UnknownFields()

    fileprivate enum CodingKeys: String, CodingKey, CaseIterable {
        case directory, graphID = "graph", endpoint, bucket, region, prefix, origin, pausedSince,
            recoveries
    }

    /// The fields of an entry. What it throws is an `UnreadableEntry.Reason`.
    private struct Fields {
        let container: KeyedDecodingContainer<CodingKeys>

        init(of decoder: any Decoder) throws {
            guard let container = try? decoder.container(keyedBy: CodingKeys.self) else {
                throw UnreadableEntry.Reason(text: "it is no JSON object")
            }
            self.container = container
        }

        func optional<T: Decodable>(_ key: CodingKeys, _ type: T.Type) throws -> T? {
            do {
                return try container.decodeIfPresent(type, forKey: key)
            } catch {
                throw UnreadableEntry.Reason(text: "its \(key.stringValue) can't be read")
            }
        }

        func text(_ key: CodingKeys) throws -> String {
            guard let text = try optional(key, String.self) else {
                throw UnreadableEntry.Reason(text: "it has no \(key.stringValue)")
            }
            return text
        }
    }

    /// The entry's directory, also if something else of the entry can't be read.
    fileprivate static func directory(from decoder: any Decoder) throws -> String {
        let directory = try Fields(of: decoder).text(.directory)
        if directory.isEmpty || directory.utf8.contains(0) {
            throw UnreadableEntry.Reason(text: "its directory can't be read")
        }
        if directory.utf8.first != UInt8(ascii: "/"), decoder.userInfo[.mayBeRelative] == nil {
            throw UnreadableEntry.Reason(text: "its directory is no absolute path")
        }
        return directory
    }

    /// Throws `UnreadableEntry.Reason`.
    public init(from decoder: any Decoder) throws {
        let fields = try Fields(of: decoder)
        directory = try Self.directory(from: decoder)
        guard let graph = GraphID(lowercaseHex: try fields.text(.graphID)) else {
            throw UnreadableEntry.Reason(text: "its graph can't be read")
        }
        graphID = graph
        endpoint = try fields.text(.endpoint)
        bucket = try fields.text(.bucket)
        region = try fields.text(.region)
        prefix = try fields.text(.prefix)
        origin = try fields.optional(.origin, GraphOrigin.self)
        pausedSince = try fields.optional(.pausedSince, Date.self)
        recoveries = try fields.optional(.recoveries, [RecoveryMark].self) ?? []
        unknown = try UnknownFields(of: decoder, besides: CodingKeys.allCases)
        // Everything shows these.
        let shown = [remote] + [origin?.from.remote, origin?.to.remote].compactMap(\.self)
            .map { RemoteOptions(endpoint: $0.endpoint, bucket: $0.bucket, prefix: $0.prefix) }
        guard (try? shown.forEach { try $0.checkForSecrets() }) != nil else {
            throw UnreadableEntry.Reason(
                text: "it has a query or a signature, which only credentials may have")
        }
    }

    public func encode(to encoder: any Encoder) throws {
        var fields = encoder.container(keyedBy: CodingKeys.self)
        try fields.encode(directory, forKey: .directory)
        try fields.encode(graphID.hex, forKey: .graphID)
        try fields.encode(endpoint, forKey: .endpoint)
        try fields.encode(bucket, forKey: .bucket)
        try fields.encode(region, forKey: .region)
        try fields.encode(prefix, forKey: .prefix)
        try fields.encodeIfPresent(origin, forKey: .origin)
        try fields.encodeIfPresent(pausedSince, forKey: .pausedSince)
        if !recoveries.isEmpty { try fields.encode(recoveries, forKey: .recoveries) }
        try unknown.encode(to: encoder)
    }

    public init(directory: String, _ graph: ConfiguredGraph) {
        self.directory = directory
        graphID = graph.graph
        endpoint = graph.remote.endpoint
        bucket = graph.remote.bucket
        region = graph.remote.region
        prefix = graph.remote.prefix
        origin = graph.origin
        pausedSince = graph.pausedSince?.wholeSeconds
        recoveries = graph.recoveries
    }

    public var remote: RemoteOptions {
        RemoteOptions(endpoint: endpoint, bucket: bucket, prefix: prefix, region: region)
    }

    /// What a recovery reads of it.
    public var graph: ConfiguredGraph {
        ConfiguredGraph(
            graphID, remote: remote, origin: origin, pausedSince: pausedSince, recoveries: recoveries)
    }

    public var isPaused: Bool { graph.isPaused }

    /// What the entry is after the step to a new place, with the fields that this version doesn't know.
    var withoutRequest: GraphConfiguration {
        var entry = self
        entry.origin = nil
        return entry
    }

    var url: URL { URL(filePath: directory, directoryHint: .isDirectory) }

    /// What joins the graph again.
    var joinCommand: String {
        shellCommand("ge sync join", shellQuoted(directory), graphID.hex, remote.arguments)
    }

    /// Strings are also equal if they only look the same, which is another place in the bucket.
    public static func == (one: GraphConfiguration, other: GraphConfiguration) -> Bool {
        one.directory.utf8.elementsEqual(other.directory.utf8) && one.graph == other.graph
            && one.unknown == other.unknown
    }
}

/// An entry that can't be read, such as one without a bucket. Programs that write the file leave
/// it as it is, until the graph is added or joined again. `ge` reads the entries by the same rules
/// (DAL/Log/ServiceConfiguration.hs), and shared/service-configuration.json checks both.
public struct UnreadableEntry: Sendable, Equatable {
    struct Reason: Error {
        /// Such as "it has no bucket". It shows no value, which can be a secret.
        var text: String
    }

    /// Nil if the entry has none that can be used.
    public fileprivate(set) var directory: String?
    public let reason: String
    /// Whether it seems to say that the user has paused the graph, or that a recovery stops it.
    fileprivate let isPaused: Bool, hasMarks: Bool
    /// Whether it seems to have the request of a move or a merge.
    let hasOrigin: Bool
    /// Nil if it has none that can be shown.
    fileprivate let region: String?
    fileprivate let value: JSONValue
    fileprivate var unknown = UnknownFields()

    fileprivate init(from decoder: any Decoder, because error: any Error) throws {
        reason = (error as? Reason)?.text ?? describe(error)
        value = try JSONValue(from: decoder)
        guard case .object(let fields) = value else {
            (isPaused, hasMarks, hasOrigin, region) = (false, false, false, nil)
            return
        }
        isPaused = fields["pausedSince"].map { $0 != .null } ?? false
        hasMarks = fields["recoveries"].map { $0 != .null && $0 != .array([]) } ?? false
        hasOrigin = fields["origin"].map { $0 != .null } ?? false
        region = if case .string(let region) = fields["region"], !region.contains("?"),
            !RemoteOptions.hasSignature(region) { region } else { nil }
        directory = try? GraphConfiguration.directory(from: decoder)
        unknown = try UnknownFields(of: decoder, besides: GraphConfiguration.CodingKeys.allCases)
    }
}

extension CodingUserInfoKey {
    /// Set if entries may name their directories relative to one that the reader knows.
    fileprivate static let mayBeRelative = CodingUserInfoKey(rawValue: "mayBeRelative")!
}

extension RemoteOptions {
    var bucketID: BucketID { BucketID(endpoint: endpoint, bucket: bucket) }

    /// Whether the endpoint needs credentials (it is not a local directory).
    public var needsCredentials: Bool { !(URL(string: endpoint)?.isFileURL ?? false) }

    /// The directory of the bucket, if the endpoint is a local one.
    var localBucket: String? {
        needsCredentials ? nil : URL(string: endpoint)?.appending(path: bucket).standardizedFileURL.path
    }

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
    fileprivate static func hasSignature(_ text: String) -> Bool {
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
        guard let url = URL(string: endpoint), let scheme = url.scheme?.lowercased(),
            ["https", "http", "file"].contains(scheme)
        else { throw ServiceError.invalidEndpoint(endpoint) }
        // Often the bucket, which the service would then take for the beginning of each key. Other
        // services can have a path.
        let host = url.host()?.lowercased() ?? ""
        guard url.path().allSatisfy({ $0 == "/" })
            || ![".r2.cloudflarestorage.com", ".amazonaws.com"].contains(where: host.hasSuffix)
        else { throw ServiceError.endpointWithPath(endpoint) }
    }

    /// Refuses a prefix that a new place can't have. A graph that has one goes on there, so
    /// `checkEndpoint` doesn't call this.
    func checkPrefix() throws {
        // First, since the error shows the prefix.
        try checkForSecrets()
        if let fault = remote.prefixFault { throw ServiceError.invalidPrefix(prefix, fault: fault) }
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
    /// The other entries, which come after those in the file. No graph syncs by them.
    public fileprivate(set) var unreadable: [UnreadableEntry] = []

    private var unknown = UnknownFields()

    private enum CodingKeys: CodingKey, CaseIterable { case graphs }

    public init(graphs: [GraphConfiguration] = []) {
        self.graphs = graphs
    }

    public init(from decoder: any Decoder) throws {
        graphs = []
        var entries = try decoder.container(keyedBy: CodingKeys.self)
            .nestedUnkeyedContainer(forKey: .graphs)
        while !entries.isAtEnd {
            let entry = try entries.superDecoder()
            do {
                graphs.append(try GraphConfiguration(from: entry))
            } catch {
                unreadable.append(try UnreadableEntry(from: entry, because: error))
            }
        }
        unknown = try UnknownFields(of: decoder, besides: CodingKeys.allCases)
    }

    public func encode(to encoder: any Encoder) throws {
        var fields = encoder.container(keyedBy: CodingKeys.self)
        var entries = fields.nestedUnkeyedContainer(forKey: .graphs)
        for graph in graphs { try entries.encode(graph) }
        for entry in unreadable { try entries.encode(entry.value) }
        try unknown.encode(to: encoder)
    }

    /// The options that name a bucket which something else than an entry records, such as a graph's
    /// database. Only entries have regions, so this takes the one of a graph in the same bucket, or
    /// the one that Amazon's endpoint names.
    public func remote(_ recorded: SyncRemote) -> RemoteOptions {
        var remote = RemoteOptions(
            endpoint: recorded.endpoint, bucket: recorded.bucket, prefix: recorded.prefix)
        let same = graphs.first { $0.remote.bucketID == remote.bucketID }
        if let same {
            remote.region = same.region
        } else if let host = URL(string: remote.endpoint)?.host()?.lowercased(),
            let name = host.wholeMatch(of: /s3\.([a-z0-9-]+)\.amazonaws\.com/)
        {
            remote.region = String(name.1)
        }
        return remote
    }

    /// The buckets of the graphs that need credentials.
    var bucketsWithCredentials: [BucketID] {
        Set(graphs.map(\.remote).filter(\.needsCredentials).map(\.bucketID))
            .sorted { $0.account < $1.account }
    }

    /// The entry of the graph in `directory`, however the entry spells it. Of several, the
    /// first one counts, as for the service. Nil if one of them can't be read, since nobody
    /// knows what that one meant.
    public func graph(directory: String) -> GraphConfiguration? {
        if unreadable(directory: directory) != nil { return nil }
        let isSame = Self.isSame(directory)
        return graphs.first { isSame($0.directory) }
    }

    /// The entry of another path at which a move or a merge of this graph waited when the graph was
    /// taken to `directory`.
    func waitingElsewhere(_ state: SyncState, _ directory: URL) -> GraphConfiguration? {
        let isSame = Self.isSame(directory.path)
        return graphs.first { !isSame($0.directory) && $0.origin?.fits(state) == true }
    }

    /// Throws if there is one. With an entry here, the graph would go on syncing with the place that
    /// it was to leave.
    func checkNothingWaitsElsewhere(_ state: SyncState, _ directory: URL) throws {
        if let entry = waitingElsewhere(state, directory), let origin = entry.origin {
            throw RecoveryError.movePendingElsewhere(directory, path: entry.directory, origin)
        }
    }

    /// The entry of the graph in `directory` that can't be read, if there is one.
    public func unreadable(directory: String) -> UnreadableEntry? {
        if unreadable.isEmpty { return nil }
        let isSame = Self.isSame(directory)
        return unreadable.first { $0.directory.map(isSame) == true }
    }

    /// Each directory that an entry names, once.
    var directories: [String] {
        var seen = SeenDirectories()
        return (graphs.map(\.directory) + unreadable.compactMap(\.directory))
            .filter { seen.insert($0) }
    }

    /// What to say to someone who has to name the bucket of the graph in `directory`.
    func needsRemote(_ directory: String) -> ServiceError {
        .needsRemote(directory, unreadable: unreadable(directory: directory)?.reason)
    }

    /// What to say once `set` has replaced an entry of `directory` that couldn't be read, of what
    /// it had and the new one lacks: what stopped the graph, and a region.
    /// - Parameter remote: that of the new entry.
    func losses(_ directory: String, replacedBy remote: RemoteOptions) -> [String] {
        let isSame = Self.isSame(directory)
        let old = unreadable.filter { $0.directory.map(isSame) == true }
        if old.isEmpty { return [] }
        let others = graphs.filter { isSame($0.directory) }.map(\.graph)
        let unread = "The old entry of \(directory) in the sync configuration couldn't be read. It had "
        var losses: [String] = []
        let lost = [
            old.contains(where: \.isPaused) || others.contains(where: \.isPaused) ? "a pause" : nil,
            old.contains(where: \.hasMarks) || others.contains { !$0.recoveries.isEmpty }
                ? "the mark of a recovery" : nil,
        ].compactMap(\.self).joined(separator: " and ")
        if !lost.isEmpty {
            losses.append(unread + "\(lost), which is lost, so nothing keeps the graph from syncing "
                + "now. \(shellCommand("ge sync pause", shellQuoted(directory))) pauses it (stop-lost)")
        }
        if old.contains(where: \.hasOrigin) || others.contains(where: { $0.origin != nil }) {
            losses.append(unread + "the request of a move or a merge that was waiting, which is "
                + "lost. If the graph is still to go there, ask for it again (stop-lost)")
        }
        // The database doesn't have it either.
        if let region = old.compactMap(\.region).first(where: { $0 != remote.region }) {
            var corrected = remote
            corrected.region = region
            losses.append(unread + "the region \(region), and the new one has \(remote.region). If the "
                + "bucket needs the old one, "
                + shellCommand("ge sync add", shellQuoted(directory), corrected.arguments)
                + " puts it back (region-lost)")
        }
        return losses
    }

    /// The entries that count, as `graph(directory:)` says it: one for each directory.
    var entries: [GraphConfiguration] { entries { FileID($0) } }

    /// - Parameter place: called once for each entry. A second look could find that two paths have
    ///   come to lead to the same directory, and give one entry twice.
    func entries(place: @escaping (String) -> FileID?) -> [GraphConfiguration] {
        var seen = SeenDirectories(place: place)
        for directory in unreadable.compactMap(\.directory) { seen.insert(directory) }
        return graphs.filter { seen.insert($0.directory) }
    }

    /// The entries whose directories hold no graph, as a join leaves one that is stopped before it
    /// creates the graph. Not one with a move or a merge that waits: its graph was taken away, and
    /// a join would lose the request.
    public var withoutAGraph: [GraphConfiguration] {
        entries.filter { $0.origin == nil && (try? LogStore.isFree($0.url)) == true }
    }

    /// The same once another step has replaced the entry in the file. Nothing if none has.
    func losses(_ directory: String, since file: ConfigurationFile) -> [String] {
        guard let now = try? file.load().graph(directory: directory) else { return [] }
        return losses(directory, replacedBy: now.remote)
    }

    /// Whether another path leads to this directory, or did before both were gone.
    private static func isSame(_ directory: String) -> (String) -> Bool {
        guard let place = FileID(directory) else {
            let path = realPath(directory)
            return { $0 == directory || realPath($0) == path }
        }
        return { $0 == directory || FileID($0) == place }
    }

    /// Adds an entry, or replaces whatever there is for the same directory, but for the
    /// fields there that this version doesn't know.
    public mutating func set(_ graph: GraphConfiguration) {
        var graph = graph
        let isSame = Self.isSame(graph.directory)
        for old in graphs where isSame(old.directory) { graph.unknown.add(old.unknown) }
        for old in unreadable where old.directory.map(isSame) == true {
            graph.unknown.add(old.unknown)
        }
        let i = graphs.firstIndex { isSame($0.directory) } ?? graphs.endIndex
        graphs = graphs[..<i] + [graph] + graphs[i...].filter { !isSame($0.directory) }
        unreadable.removeAll { $0.directory.map(isSame) == true }
    }

    /// Removes whatever there is for a directory.
    mutating func remove(_ directory: String) {
        let isSame = Self.isSame(directory)
        graphs.removeAll { isSame($0.directory) }
        unreadable.removeAll { $0.directory.map(isSame) == true }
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
    /// Flushes files and directories. A test can make it fail.
    var flushFiles: @Sendable ([URL]) throws -> Void = { try DurableFile.flush($0) }
    /// The file names graphs inside of this directory relative to it, for one whose path can
    /// change. Everybody else sees whole paths.
    private let base: String?
    private var file: LockedFile<ServiceConfiguration> {
        LockedFile(
            url: url, empty: ServiceConfiguration(),
            userInfo: base == nil ? [:] : [.mayBeRelative: true], onWait: onWait,
            flushFiles: flushFiles)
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
        for i in configuration.unreadable.indices {
            configuration.unreadable[i].directory = configuration.unreadable[i].directory.map(path)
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
        try await change(body) { $0 }
    }

    func change<T, U>(
        _ body: (inout ServiceConfiguration) async throws -> T, then next: (T) async throws -> U
    ) async throws -> U {
        try await file.change({ stored in
            var configuration = whole(stored)
            let result = try await body(&configuration)
            stored = mapped(configuration, self.stored)
            return result
        }, then: { result in
            // Also if what comes after the change fails.
            defer { DarwinNotification.post(Self.changedNotification) }
            return try await next(result)
        })
    }

    /// Makes sure that what `load` gives is on stable storage, whoever wrote it.
    func flush() throws { try file.flush() }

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
        _ body: @Sendable (inout ConfiguredGraph?) async throws -> T
    ) async throws -> T {
        try await file.change { configuration in
            let old = configuration.graph(directory: directory)?.graph
            var graph = old
            let result = try await body(&graph)
            if let graph, graph != old {
                configuration.set(GraphConfiguration(directory: directory, graph))
            }
            return result
        }
    }

    func flush() throws { try file.flush() }
}

/// An absolute path for one given on the command line. It keeps `..`, since only the file
/// system knows where that leads after a symbolic link.
func absolutePath(_ path: String, relativeTo base: URL) -> String {
    let expanded = (path as NSString).expandingTildeInPath
    return expanded.hasPrefix("/") ? expanded : "\(base.path)/\(expanded)"
}

/// Tells which paths lead to directories that others before them lead to.
private struct SeenDirectories {
    private let place: (String) -> FileID?
    private var paths: Set<String> = []
    private var places: Set<FileID> = []

    init(place: @escaping (String) -> FileID? = { FileID($0) }) { self.place = place }

    /// - Returns: whether it is a new one.
    @discardableResult
    mutating func insert(_ path: String) -> Bool {
        let isNewPath = paths.insert(path).inserted
        guard let place = place(path) else { return isNewPath }
        return places.insert(place).inserted && isNewPath
    }
}
