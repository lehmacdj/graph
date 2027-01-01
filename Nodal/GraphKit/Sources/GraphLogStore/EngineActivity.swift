import Foundation
import GraphEncryption
import GraphLog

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

    /// What isn't uploaded before the device is on Wi-Fi: files above
    /// `LogStore.largestUnaskedFile`, and the changes that name them.
    public struct Held: Codable, Sendable, Equatable, CustomStringConvertible {
        /// None for files that only a repair sends.
        public var changes: Int
        /// Only the large ones.
        public var files: Int
        /// Of these files, in bytes.
        public var size: Int64
        /// Whether a repair goes on that has found everything that the bucket lacks, and has nothing
        /// else left to send.
        public var isRestOfRepair = false

        public init(changes: Int, files: Int, size: Int64) {
            (self.changes, self.files, self.size) = (changes, files, size)
        }
    }

    public var sending: Files?
    public var receiving: Files?
    public var held: Held?
    /// By this device's clock, in milliseconds.
    public var nextTry: Int64?
    /// How many files aren't downloaded before the device is on Wi-Fi. Nil if none.
    public var waitingForWiFi: Int?
    /// How many aren't before Low Power Mode is off or the device is plugged in. If both is in their
    /// way, they are the same ones, and not to be added up.
    public var waitingForPower: Int?

    public init(
        sending: Files? = nil, receiving: Files? = nil, held: Held? = nil, nextTry: Int64? = nil,
        waitingForWiFi: Int? = nil, waitingForPower: Int? = nil
    ) {
        (self.sending, self.receiving, self.held) = (sending, receiving, held)
        self.nextTry = nextTry
        (self.waitingForWiFi, self.waitingForPower) = (waitingForWiFi, waitingForPower)
    }

    public var waiting: Int? { waitingForWiFi ?? waitingForPower }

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

    /// Files have no names, so this is what a link to a node with this file as its data is called.
    /// - Parameter hash: in hexadecimal digits.
    public func nameOfFile(_ hash: String) throws -> String? {
        guard let hash = ContentHash(hex: hash) else { return nil }
        return try read {
            // anything can link to a node, and one of its names is enough
            let labels = try db.rows(
                """
                SELECT DISTINCT l FROM edge WHERE o IN (SELECT n FROM data WHERE hash = ?) LIMIT 100
                """, [hash]
            ).compactMap { NodeID($0.text(0)) }.filter { SystemNodes.labelNames[$0] == nil }
            return try LabelReader(tables: tables, blobs: blobs).labels(Set(labels)).values
                .filter { $0.shownText?.isEmpty == false }
                .min { GraphLabel.isListed($0, before: $1) }?.shownText
        }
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
