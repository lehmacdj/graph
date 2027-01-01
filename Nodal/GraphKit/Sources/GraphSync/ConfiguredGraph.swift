import Foundation
import GraphEncryption
import GraphLogStore
import GraphStore

/// How the program that runs the engines is configured to sync a graph
/// (docs/storage-sync/commands-and-configuration.md, Sync configuration).
public struct ConfiguredGraph: Sendable, Equatable {
    /// The graph that the directory syncs with. The database can hold another one.
    public var graph: GraphID
    public var remote: RemoteOptions
    /// Only while a move or a merge waits for the next engine.
    public var origin: GraphOrigin?
    /// Since when the user has paused the graph. Nil if it isn't paused.
    public var pausedSince: Date?
    /// Of recoveries that wait, run, or were interrupted.
    public var recoveries: [RecoveryMark]

    public var place: GraphPlace { GraphPlace(graph, remote.remote) }
    public var isPaused: Bool { pausedSince != nil }
    /// Whether no engine may sync the graph.
    public var isStopped: Bool { isPaused || !recoveries.isEmpty }

    public init(
        _ graph: GraphID, remote: RemoteOptions, origin: GraphOrigin? = nil,
        pausedSince: Date? = nil, recoveries: [RecoveryMark] = []
    ) {
        self.graph = graph
        self.remote = remote
        self.origin = origin
        self.pausedSince = pausedSince
        self.recoveries = recoveries
    }

    /// Everything that keeps the graph from syncing, as texts for the user.
    public func stops(of directory: URL) -> [RecoveryError] {
        (isPaused ? [.paused(directory)] : [])
            + recoveries.map { .recoveryUnfinished(directory, $0) }
    }

    /// Throws if no engine may sync the graph.
    public func checkNotStopped(_ directory: URL) throws {
        if let stop = stops(of: directory).first { throw stop }
    }

    /// Throws while a move or a merge waits.
    public func checkNothingWaits(_ directory: URL) throws {
        if let origin { throw RecoveryError.movePending(directory, origin, isStopped: isStopped) }
    }
}

/// The request of a move or a merge, in the entry that names the new place already
/// (docs/storage-sync/rebuilding-and-recovery.md, The place of a graph). Whoever starts the
/// next engine takes the database there first.
public struct GraphOrigin: Sendable, Equatable {
    public enum Kind: Sendable, Equatable {
        case move
        /// The database becomes a new device of the graph there, which has this key.
        case merge(key: KeyID)

        public var name: String {
            switch self {
            case .move: "move"
            case .merge: "merge"
            }
        }

        var key: KeyID? { if case .merge(let key) = self { key } else { nil } }
    }

    public var kind: Kind
    /// Where the database is until then.
    public var from: GraphPlace
    /// Where it goes. If the entry names another place by now, somebody has changed it since.
    public var to: GraphPlace
    /// That of the database until then.
    public var device: DeviceID
    private var unknown = UnknownFields()

    public init(_ kind: Kind, from: GraphPlace, to: GraphPlace, device: DeviceID) {
        (self.kind, self.from, self.to, self.device) = (kind, from, to, device)
    }
}

extension GraphOrigin: Codable {
    private enum CodingKeys: CodingKey, CaseIterable { case kind, from, to, device, key }

    private struct Place: Codable {
        var graph: String
        var endpoint, bucket, prefix: String?

        init(_ place: GraphPlace) {
            graph = place.graph.hex
            (endpoint, bucket, prefix) =
                (place.remote?.endpoint, place.remote?.bucket, place.remote?.prefix)
        }

        /// Nil if it has only some parts of a bucket.
        var place: GraphPlace? {
            guard let graph = GraphID(lowercaseHex: graph) else { return nil }
            if let endpoint, let bucket, let prefix {
                return GraphPlace(
                    graph, SyncRemote(endpoint: endpoint, bucket: bucket, prefix: prefix))
            }
            return endpoint == nil && bucket == nil && prefix == nil ? GraphPlace(graph, nil) : nil
        }
    }

    public init(from decoder: any Decoder) throws {
        let fields = try decoder.container(keyedBy: CodingKeys.self)
        func wrong(_ key: CodingKeys) -> any Error {
            DecodingError.dataCorruptedError(
                forKey: key, in: fields, debugDescription: "This isn't as this program writes it")
        }
        func id<ID: FixedBytesIdentifier>(_ key: CodingKeys) throws -> ID {
            guard let id = ID(lowercaseHex: try fields.decode(String.self, forKey: key)) else {
                throw wrong(key)
            }
            return id
        }
        func place(_ key: CodingKeys) throws -> GraphPlace {
            guard let place = try fields.decode(Place.self, forKey: key).place else {
                throw wrong(key)
            }
            return place
        }
        switch try fields.decode(String.self, forKey: .kind) {
        case "move": kind = .move
        case "merge": kind = .merge(key: try id(.key))
        default: throw wrong(.kind)
        }
        (from, to, device) = (try place(.from), try place(.to), try id(.device))
        if to.remote == nil { throw wrong(.to) }
        unknown = try UnknownFields(of: decoder, besides: CodingKeys.allCases)
    }

    public func encode(to encoder: any Encoder) throws {
        var fields = encoder.container(keyedBy: CodingKeys.self)
        try fields.encode(kind.name, forKey: .kind)
        try fields.encode(Place(from), forKey: .from)
        try fields.encode(Place(to), forKey: .to)
        try fields.encode(device.hex, forKey: .device)
        if case .merge(let key) = kind { try fields.encode(key.hex, forKey: .key) }
        try unknown.encode(to: encoder)
    }
}

/// What a recovery puts into the entry of a graph, so that no engine syncs it. Only that
/// recovery takes it out again, or the user with `ge sync resume`.
public struct RecoveryMark: Codable, Sendable, Equatable {
    /// A newer version can have others.
    public struct Kind: RawRepresentable, Codable, Sendable, Equatable {
        public let rawValue: String
        public init(rawValue: String) { self.rawValue = rawValue }

        public static let rebuild = Kind(rawValue: "rebuild")
        public static let merge = Kind(rawValue: "merge")
        public static let move = Kind(rawValue: "move")
        /// The graph is being removed from this device.
        public static let removal = Kind(rawValue: "removal")
    }

    public let id: String
    public let kind: Kind
    public let since: Date
    private var unknown = UnknownFields()

    private enum CodingKeys: CodingKey, CaseIterable { case id, kind, since }

    public init(_ kind: Kind, since: Date = .now) {
        id = UUID().uuidString
        self.kind = kind
        self.since = since.wholeSeconds
    }

    public init(from decoder: any Decoder) throws {
        let fields = try decoder.container(keyedBy: CodingKeys.self)
        id = try fields.decode(String.self, forKey: .id)
        kind = try fields.decode(Kind.self, forKey: .kind)
        since = try fields.decode(Date.self, forKey: .since)
        unknown = try UnknownFields(of: decoder, besides: CodingKeys.allCases)
    }

    public func encode(to encoder: any Encoder) throws {
        var fields = encoder.container(keyedBy: CodingKeys.self)
        try fields.encode(id, forKey: .id)
        try fields.encode(kind, forKey: .kind)
        try fields.encode(since, forKey: .since)
        try unknown.encode(to: encoder)
    }
}

extension Date {
    /// As the configuration file has it.
    package var wholeSeconds: Date {
        Date(timeIntervalSince1970: timeIntervalSince1970.rounded(.down))
    }

    /// For the user, in local time.
    package var shown: String { shown(in: .current) }

    package func shown(in timeZone: TimeZone) -> String {
        let formatter = DateFormatter()
        formatter.timeZone = timeZone
        formatter.locale = Locale(identifier: "en_US_POSIX")
        formatter.dateFormat = "yyyy-MM-dd HH:mm"
        return formatter.string(from: self)
    }
}

/// The configuration entry of one graph: in the file of the sync service, or in the
/// app's settings on iOS.
public protocol GraphEntry: Sendable {
    /// Nil if the graph isn't configured.
    func read() async throws -> ConfiguredGraph?
    /// Changes what the entry is at this moment, which no other program changes
    /// meanwhile. When this returns, it is on stable storage, and the program that runs
    /// the engines was told, also if nothing is different. That program stops the engine
    /// of an entry that is stopped or names another bucket, and begins with one that
    /// isn't stopped, which waits for the graph's lock.
    func change<T: Sendable>(
        _ body: @Sendable (inout ConfiguredGraph?) async throws -> T
    ) async throws -> T
    /// Makes sure that what `read` gives is on stable storage, whoever wrote it.
    func flush() async throws
}

public actor InMemoryGraphEntry: GraphEntry {
    private var entry: ConfiguredGraph?
    private var isChanging = false
    private var waiters: [CheckedContinuation<Void, Never>] = []
    private let onChange: @Sendable (ConfiguredGraph?) async throws -> Void

    /// - Parameter onChange: stops and starts engines, after each change.
    public init(
        _ entry: ConfiguredGraph? = nil,
        onChange: @escaping @Sendable (ConfiguredGraph?) async throws -> Void = { _ in }
    ) {
        self.entry = entry
        self.onChange = onChange
    }

    public func read() -> ConfiguredGraph? { entry }

    public func change<T: Sendable>(
        _ body: @Sendable (inout ConfiguredGraph?) async throws -> T
    ) async throws -> T {
        while isChanging { await withCheckedContinuation { waiters.append($0) } }
        isChanging = true
        let result: Result<T, any Error>
        do {
            var new = entry
            result = .success(try await body(&new))
            entry = new
        } catch {
            result = .failure(error)
        }
        isChanging = false
        for waiter in waiters { waiter.resume() }
        waiters = []
        let value = try result.get()
        try await onChange(entry)
        return value
    }

    public func flush() {}
}
