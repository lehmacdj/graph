import Foundation

/// What an engine sends and receives at one moment, and when it tries again what has failed, for
/// whoever shows how a graph syncs. It is only shown: an engine goes on if it can't write it.
public struct EngineActivity: Codable, Sendable, Equatable {
    /// Files on their way. Those of a kind count from when nothing was under way.
    public struct Files: Codable, Sendable, Equatable {
        public var done: Int
        public var all: Int
        /// Nil if nobody knows them.
        public var size: Size?
        /// Those that are large enough to be shown one by one.
        public var large: [File]

        public init(done: Int, all: Int, size: Size? = nil, large: [File] = []) {
            (self.done, self.all, self.size, self.large) = (done, all, size, large)
        }
    }

    /// In bytes.
    public struct Size: Codable, Sendable, Equatable {
        public var done: Int64
        public var all: Int64

        public init(done: Int64, all: Int64) { (self.done, self.all) = (done, all) }
    }

    public struct File: Codable, Sendable, Equatable {
        /// In hexadecimal digits.
        public var hash: String
        public var size: Size

        public init(hash: String, size: Size) { (self.hash, self.size) = (hash, size) }
    }

    public var sending: Files?
    public var receiving: Files?
    /// By this device's clock, in milliseconds.
    public var nextTry: Int64?

    public init(sending: Files? = nil, receiving: Files? = nil, nextTry: Int64? = nil) {
        (self.sending, self.receiving, self.nextTry) = (sending, receiving, nextTry)
    }

    public var isEmpty: Bool { self == EngineActivity() }
}

/// An engine that is killed leaves it behind, and the next program that holds the engine lock may be
/// one that doesn't replace it, such as a rebuild. So it says whose it is.
private struct RecordedActivity: Codable {
    var process: pid_t
    var activity: EngineActivity

    /// One that this program may not signal is there too.
    var isCurrent: Bool { kill(process, 0) == 0 || errno != ESRCH }
}

extension LogStore {
    /// Empty if the engine that wrote it is gone, or if another version wrote something else.
    public func activity() throws -> EngineActivity {
        let text = try read { try tables.syncState(SyncStateKey.activity)?.text }
        let recorded = text.flatMap {
            try? JSONDecoder().decode(RecordedActivity.self, from: Data($0.utf8))
        }
        return recorded.flatMap { $0.isCurrent ? $0.activity : nil } ?? EngineActivity()
    }

    /// Writes nothing if it is the same.
    public func setActivity(_ activity: EngineActivity) async throws {
        if try self.activity() == activity { return }
        try await transaction(by: .engine) {
            if activity.isEmpty {
                try tables.dropSyncState(SyncStateKey.activity)
            } else {
                try tables.setJSON(
                    SyncStateKey.activity, RecordedActivity(process: getpid(), activity: activity))
            }
        }
        tellOtherPrograms()
    }
}
