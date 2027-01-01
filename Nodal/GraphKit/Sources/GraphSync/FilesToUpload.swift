import GraphEncryption
import GraphLogStore
import Synchronization

/// The files that `FileUploads` knows. Whenever one ends, the engine asks which is next and
/// what is wrong, and there can be very many. So the answers are kept as the files change,
/// and don't need a look at each of them.
struct FilesToUpload {
    struct File {
        var size: Int64
        /// Those that name it, by their numbers.
        var changes: Set<Int64> = []
        /// The first of them. Files are uploaded in this order until they fail.
        var first: Int64
        /// Whether the repair waits for it, also if no unsent change names it.
        var isOfRepair = false
        var outcome: Outcome?
        var upload: Task<Void, Never>?
        /// How much of it has gone up, while that is known.
        var sent: SentBytes?
        var failure: Failure?
        /// How many of them make its next wait longer.
        var failures = 0
        /// How often it has failed since the bucket could last be reached again. This and
        /// `firstRetry` say whether its failure is over, so they stay when somebody ends the waits.
        var failuresInARow = 0
        /// After a failure, it isn't tried before this.
        var retry: ContinuousClock.Instant?
        /// What `retry` was after its last failure.
        var firstRetry: ContinuousClock.Instant?
        /// Whether the connection once didn't hold until all of a large file was sent.
        var wasCutOff = false
        /// The number of its last failure among those of all files. Whatever has failed goes behind
        /// the others, so that files which always fail don't keep them from their turn.
        var lastFailure = 0
        /// Whether it waits for a connection that isn't metered.
        var isHeld = false

        /// Whether nothing happens with it, although it isn't settled.
        var isIdle: Bool { outcome == nil && upload == nil }
        var isWaiting: Bool { isIdle && !isHeld }
        var isLarge: Bool { size > FileUploads.largeSize }

        enum Outcome {
            case inBucket
            /// Neither the bucket nor this device has it.
            case missing
        }

        /// Why a file couldn't be uploaded.
        struct Failure: Error, CustomStringConvertible {
            var description: String
            /// It isn't about this file: the bucket couldn't be reached, or refused more than the file.
            var isTemporary: Bool
            /// The bucket takes none of this size, over whatever connection.
            var isAboutTheSize = false
        }
    }

    /// Grows while a request sends a file. Nil before that.
    final class SentBytes: Sendable {
        private let value = Mutex<Int64?>(nil)
        var bytes: Int64? { value.withLock { $0 } }
        func set(_ bytes: Int64) { value.withLock { $0 = bytes } }
    }

    struct Total: Equatable {
        var files = 0
        var bytes: Int64 = 0

        static func += (total: inout Total, file: File) {
            total.files += 1
            total.bytes += file.size
        }
        static func -= (total: inout Total, file: File) {
            total.files -= 1
            total.bytes -= file.size
        }
    }

    private(set) var all: [ContentHash: File] = [:]
    /// Those that aren't settled.
    private(set) var left = Total()
    /// Those that were settled since somebody began to count.
    var done = Total()
    private(set) var inFlight: Set<ContentHash> = []
    /// Those that wait for a connection that isn't metered. They count as `left` too.
    private(set) var held: Set<ContentHash> = []
    private(set) var totalOfHeld = Total()
    /// Why files failed, each with the first change that names it. A failure stays until the
    /// file is settled, also while it is tried again.
    private(set) var failures: [ContentHash: (first: Int64, failure: File.Failure)] = [:]
    private(set) var ofRepair: Set<ContentHash> = []
    /// Those that are settled and that no change waits for.
    private(set) var unneeded: Set<ContentHash> = []
    /// Those that may begin, and those that wait for their time after a failure. Entries that
    /// are no longer right are dropped when they come first.
    private var due = Size.allCases.map { _ in Heap(isBefore: Entry.isBefore) }
    private var later = Heap { $0.retry! < $1.retry! }
    /// How many entries were looked at (counted work, for tests).
    private(set) var looks = 0

    subscript(_ hash: ContentHash) -> File? {
        get { all[hash] }
        set {
            let old = all[hash]
            all[hash] = newValue
            func keep(_ set: WritableKeyPath<Self, Set<ContentHash>>, _ isIn: (File) -> Bool) {
                switch (old.map(isIn) ?? false, newValue.map(isIn) ?? false) {
                case (false, true): self[keyPath: set].insert(hash)
                case (true, false): self[keyPath: set].remove(hash)
                default: break
                }
            }
            if let old, old.outcome == nil {
                left -= old
                if let newValue, newValue.outcome != nil { done += newValue }
            }
            if let newValue, newValue.outcome == nil { left += newValue }
            func isHeld(_ file: File) -> Bool { file.isHeld && file.outcome == nil }
            if let old, isHeld(old) { totalOfHeld -= old }
            if let newValue, isHeld(newValue) { totalOfHeld += newValue }
            keep(\.held, isHeld)
            keep(\.inFlight) { $0.upload != nil }
            keep(\.ofRepair, \.isOfRepair)
            keep(\.unneeded) { $0.outcome != nil && $0.changes.isEmpty }
            if let newValue, let failure = newValue.failure {
                failures[hash] = (newValue.first, failure)
            } else if old?.failure != nil {
                failures[hash] = nil
            }
            if let entry = newValue.flatMap({ Entry(hash, $0) }),
                old.flatMap({ Entry(hash, $0) }) != entry
            {
                insert(entry)
            }
        }
    }

    private mutating func insert(_ entry: Entry, isDue: Bool = false) {
        if entry.retry != nil, !isDue {
            later.insert(entry)
        } else {
            due[entry.size.rawValue].insert(entry)
        }
    }

    /// The first file that may begin at this time, which is never before that of an earlier
    /// call. While a large one is in flight, the others pass those that are large.
    /// - Parameter isSmallFirst: whether smaller ones pass larger ones, unless they have failed.
    mutating func next(
        at now: ContinuousClock.Instant, isSmallFirst: Bool = false
    ) -> ContentHash? {
        takeDue(at: now)
        let hasLarge = inFlight.contains { all[$0]!.isLarge }
        var next: Entry?
        for size in Size.allCases where !(size == .large && hasLarge) {
            guard let entry = Self.first(of: &due[size.rawValue], in: all, looks: &looks) else { continue }
            let isBefore = next.map {
                isSmallFirst ? entry.lastFailure < $0.lastFailure : Entry.isBefore(entry, $0)
            }
            if isBefore ?? true { next = entry }
        }
        return next?.hash
    }

    /// The first that may begin, small ones first, or else the one whose time comes first. That
    /// looks at all of them, for what a person asks for now and then.
    mutating func nextOrWaiting(at now: ContinuousClock.Instant) -> ContentHash? {
        if let hash = next(at: now, isSmallFirst: true) { return hash }
        let hasLarge = inFlight.contains { all[$0]!.isLarge }
        return all.filter { $1.isWaiting && !(hasLarge && $1.isLarge) }
            .min { ($0.value.retry ?? now, $0.key) < ($1.value.retry ?? now, $1.key) }?.key
    }

    /// When the next of those that wait for their time is due, if that is after this one.
    mutating func nextRetry(after now: ContinuousClock.Instant) -> ContinuousClock.Instant? {
        takeDue(at: now)
        return later.first?.retry
    }

    /// Afterwards, the first of `later` is right, and not yet due.
    private mutating func takeDue(at now: ContinuousClock.Instant) {
        while let entry = Self.first(of: &later, in: all, looks: &looks), entry.retry! <= now {
            later.removeFirst()
            insert(entry, isDue: true)
        }
    }

    /// It gets the heap itself, since a key path into `due` would copy all entries at each change.
    private static func first(
        of heap: inout Heap, in all: [ContentHash: File], looks: inout Int
    ) -> Entry? {
        while let entry = heap.first {
            looks += 1
            if all[entry.hash].flatMap({ Entry(entry.hash, $0) }) == entry { return entry }
            heap.removeFirst()
        }
        return nil
    }

    private enum Size: Int, CaseIterable {
        case small, medium, large

        init(_ file: File) {
            self = file.isLarge ? .large : file.size > FileUploads.smallSize ? .medium : .small
        }
    }

    /// A file that waits, and what decides when it begins.
    private struct Entry: Equatable {
        var hash: ContentHash
        var first: Int64
        var lastFailure: Int
        var size: Size
        var retry: ContinuousClock.Instant?

        /// Nil if the file isn't to begin.
        init?(_ hash: ContentHash, _ file: File) {
            guard file.isWaiting else { return nil }
            (self.hash, first, lastFailure) = (hash, file.first, file.lastFailure)
            (size, retry) = (Size(file), file.retry)
        }

        /// The order in which files begin.
        static func isBefore(_ one: Entry, _ other: Entry) -> Bool {
            (one.lastFailure, one.first, one.hash) < (other.lastFailure, other.first, other.hash)
        }
    }

    /// A binary heap.
    private struct Heap {
        let isBefore: (Entry, Entry) -> Bool
        private var entries: [Entry] = []

        init(isBefore: @escaping (Entry, Entry) -> Bool) { self.isBefore = isBefore }

        var first: Entry? { entries.first }

        mutating func insert(_ entry: Entry) {
            entries.append(entry)
            var child = entries.count - 1
            while child > 0, case let parent = (child - 1) / 2,
                isBefore(entries[child], entries[parent])
            {
                entries.swapAt(child, parent)
                child = parent
            }
        }

        mutating func removeFirst() {
            entries.swapAt(0, entries.count - 1)
            entries.removeLast()
            var parent = 0
            while true {
                var least = parent
                for child in [2 * parent + 1, 2 * parent + 2]
                where child < entries.count && isBefore(entries[child], entries[least]) {
                    least = child
                }
                if least == parent { return }
                entries.swapAt(parent, least)
                parent = least
            }
        }
    }
}
