import Foundation
import GraphLogStore

/// What an engine takes from its surroundings. A test gives a clock and pauses
/// of its own, and so decides when everything happens.
public struct EngineOptions: Sendable {
    /// An existing directory for the engine's temporary files.
    public var cache: URL
    /// The name of this device for its status, asked at each discovery.
    public var deviceName: @Sendable () -> String
    /// The program and system, only to be shown, such as "graph-syncd 0.4,
    /// macOS 27.1".
    public var program: String
    public var retries = RetryPolicy.standard
    /// How many segments are fetched at once, and as many requests are made for files.
    public var fetchesInFlight = RemoteGraph.fetchesInFlight
    /// How many files are uploaded at once.
    public var filesInFlight = 4
    /// How many files that the bucket lacks a repair takes at once.
    public var filesOfRepair = 1_000
    /// The bucket that the configuration names at this moment. The engine asks when
    /// a repair of another bucket than its own is requested. Nil if there is none,
    /// or it isn't known: then the engine leaves the request to another one.
    public var configuredRemote: @Sendable () -> SyncRemote? = { nil }
    /// Whether the graph's entry is paused or has a recovery's mark at this moment
    /// (`ConfiguredGraph.isStopped`). The engine asks right before it carries out a request
    /// to retire a device or to rejoin, and leaves the request alone then.
    public var isStopped: @Sendable () -> Bool = { false }
    public var now: @Sendable () -> ContinuousClock.Instant = { .now }
    public var sleep: @Sendable (Duration) async throws -> Void = { try await Task.sleep(for: $0) }

    public init(cache: URL, deviceName: @escaping @Sendable () -> String, program: String) {
        self.cache = cache
        self.deviceName = deviceName
        self.program = program
    }
}
