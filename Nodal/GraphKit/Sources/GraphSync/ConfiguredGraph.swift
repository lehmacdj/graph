import Foundation
import GraphStore

/// How the program that runs the engines is configured to sync a graph
/// (docs/storage-sync-next/commands-and-configuration.md, Sync configuration).
public struct ConfiguredGraph: Sendable, Equatable {
    public var remote: RemoteOptions
    /// Since when the user has paused the graph. Nil if it isn't paused.
    public var pausedSince: Date?
    /// Of recoveries that wait, run, or were interrupted.
    public var recoveries: [RecoveryMark]

    public var isPaused: Bool { pausedSince != nil }
    /// Whether no engine may sync the graph.
    public var isStopped: Bool { isPaused || !recoveries.isEmpty }

    public init(
        remote: RemoteOptions, pausedSince: Date? = nil, recoveries: [RecoveryMark] = []
    ) {
        self.remote = remote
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
        _ body: @Sendable (inout ConfiguredGraph?) throws -> T
    ) async throws -> T
}

public actor InMemoryGraphEntry: GraphEntry {
    private var entry: ConfiguredGraph?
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
        _ body: @Sendable (inout ConfiguredGraph?) throws -> T
    ) async throws -> T {
        let result = try body(&entry)
        try await onChange(entry)
        return result
    }
}
