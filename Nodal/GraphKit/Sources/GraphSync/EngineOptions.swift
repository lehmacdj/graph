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
    /// The size in bytes of the largest file that is uploaded over any connection.
    public var largestUnaskedUpload = Int64(LogStore.largestUnaskedFile)
    /// How many files that the bucket lacks a repair takes at once.
    public var filesOfRepair = 1_000
    /// Whether the graph's entry is paused or has a recovery's mark at this moment
    /// (`ConfiguredGraph.isStopped`). The engine asks right before it carries out a request
    /// to retire a device or to rejoin, and leaves the request alone then.
    public var isStopped: @Sendable () -> Bool = { false }
    /// Called by `SyncEngine.run` after each cycle, whatever came of it, before the next one. When
    /// the engine is to stop, its task is cancelled.
    public var didCycle: @Sendable (SyncEngine.Cycle) async -> Void = { _ in }
    /// How long files have to be under way until other programs learn of them, and then until they
    /// learn again how far they are.
    public var activityPause: @Sendable () async throws -> Void = {
        try await Task.sleep(for: .seconds(10))
    }
    /// Whether syncing has failed only for the time in which this or an earlier engine tried. The app
    /// on iOS has a rule of its own (`EmbeddedService`).
    public var leavesOutGaps = false
    public var pinnedFiles = PinnedFilesMemory()
    /// Now and after each change. Nil for a bucket that needs no connection, and then no file waits.
    public var conditions: (@Sendable () -> AsyncStream<DeviceConditions>)?
    public var now: @Sendable () -> ContinuousClock.Instant = { .now }
    public var sleep: @Sendable (Duration) async throws -> Void = { try await Task.sleep(for: $0) }

    public init(cache: URL, deviceName: @escaping @Sendable () -> String, program: String) {
        self.cache = cache
        self.deviceName = deviceName
        self.program = program
    }
}
