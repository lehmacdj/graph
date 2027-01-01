import Foundation
import GraphEncryption
import GraphLog
import GraphStore

/// What may be lost when a graph leaves its bucket, in a move or a merge, by all
/// that this device could find out. `description` is the text for the user, who
/// decides whether to go on.
public struct LeavingReport: Sendable, Equatable, CustomStringConvertible {
    /// The bucket. Nil if the database doesn't name it.
    public var remote: SyncRemote?
    /// Why this device couldn't read everything there. Nil if it has.
    public var unfinished: String?
    /// Changes that something names and neither this device nor the bucket has, and
    /// how many of them each device wrote.
    public var missingChanges = 0
    var writers = ""
    /// Objects there that can't be used, also if the user has dismissed the notices.
    var unusable = UnusableObjects()
    /// How many of them have changes and can't be read. Not more than
    /// `UnusableObjects.most` are known.
    public var unreadableSegments: Int { unusable.invalid.count }
    /// Whether a newer program wrote something there that this one can't read.
    public var needsUpgrade: Bool { !unusable.newer.isEmpty }
    /// Whether changes that this device has wait for an update of this program,
    /// which can't tell which files they need.
    public var hasWaitingChanges = false
    /// Changes whose bytes are damaged here, so that they can't be sent.
    public var damagedChanges = 0
    /// Files that changes name and that this device doesn't have, each with the
    /// reason.
    public var files: [ContentHash: String] = [:]
    /// The first nodes with such files.
    var nodes = ""
    /// The other devices of the graph that aren't retired.
    public var otherDevices: [String] = []
    /// What is only here until this device is on Wi-Fi. It comes along, so it isn't lost.
    public var waiting: EngineActivity.Held?

    /// For `hasChanged`: how far it has read the log, and the `missingChanges`.
    var mark = LogMark()
    var missing = RangeSet<Int64>()

    /// Whether nothing is known that would be lost.
    public var isComplete: Bool {
        unfinished == nil && missingChanges == 0 && unreadableSegments == 0 && !needsUpgrade
            && !hasWaitingChanges && damagedChanges == 0 && files.isEmpty
    }

    public var description: String {
        func count(_ number: Int, _ what: String) -> String {
            "\(number) \(what)\(number == 1 ? "" : "s")"
        }
        let bucket = remote.map { "\($0)" } ?? "the old bucket"
        var lines: [String] = []
        if let unfinished {
            lines.append(
                "This device couldn't read everything in \(bucket), and what it hasn't read "
                    + "stays behind (old-bucket-unread): \(unfinished)")
        }
        if missingChanges > 0 {
            lines.append(
                "\(count(missingChanges, "change")) (\(writers)) can't be found, neither here nor "
                    + "in the bucket. Another device may not have sent them yet, or a backup may "
                    + "have them (changes-missing).")
        }
        if unreadableSegments > 0 {
            let objects = unreadableSegments < UnusableObjects.most
                ? count(unreadableSegments, "object") : "At least 1,000 objects"
            lines.append(
                "\(objects) in the bucket can't be read, and changes "
                    + "in them may stay behind (invalid-segment).")
        }
        if needsUpgrade {
            lines.append(
                "A newer version of the program wrote something in the bucket that this one can't "
                    + "read, so it stays behind. Update this program first (upgrade-needed).")
        }
        if hasWaitingChanges {
            lines.append(
                "Some changes wait for an update of this program, which can't tell whether their "
                    + "files are here. Update it first (upgrade-needed).")
        }
        if damagedChanges > 0 {
            lines.append(
                "\(count(damagedChanges, "change")) in the database of this device "
                    + "\(damagedChanges == 1 ? "is" : "are") damaged and can't be sent "
                    + "(damaged-change).")
        }
        if !files.isEmpty {
            let reasons = Dictionary(grouping: files.values, by: \.self)
                .sorted { ($1.value.count, $0.key) < ($0.value.count, $1.key) }
                .map { reason, files in
                    files.count == self.files.count ? reason : "\(files.count) of them: \(reason)"
                }
            lines.append(
                "\(count(files.count, "file"))\(nodes) that changes name can't be brought along "
                    + "(file-missing). " + reasons.prefix(3).joined(separator: "; ")
                    + (reasons.count > 3 ? "; …" : ""))
        }
        lines.append(
            isComplete
                ? "This device has everything that is in \(bucket)."
                : "What stays behind may be lost to the graph.")
        if let waiting {
            let isOne = waiting.files == 1
            lines.append(
                "\(waiting.largeFiles) \(isOne ? "isn't" : "aren't") in the old bucket and "
                    + "\(isOne ? "goes" : "go") to the new one, at the latest once this device is on "
                    + "Wi-Fi. Until then, this device may have the only copy (waiting-for-wifi).")
        }
        if !otherDevices.isEmpty {
            lines.append(
                "What the graph's other devices (\(otherDevices.joined(separator: ", "))) write to "
                    + "the old bucket from now on doesn't come along.")
        }
        return lines.joined(separator: "\n")
    }
}

/// The look at the old bucket before a graph leaves it
/// (docs/storage-sync/rebuilding-and-recovery.md, Moving a graph): the repair
/// there, and the download of every file that a change names and this device lacks.
/// The graph's engine does the work, in whatever process it runs. This asks it
/// through the database, and can be begun again at any time.
///
/// `run` waits for the engine. A test or harness calls `advance` between the
/// engine's cycles instead.
public actor LastLook {
    public typealias Progress = EngineProgress<LeavingReport>

    private let store: LogStore
    /// The graph when this began.
    private let source: SyncState
    /// Why nothing can be asked of an engine.
    private let refusal: String?

    /// How far `unread` goes, which is what is to be read of the log.
    private var mark = LogMark()
    private var unread: [LogMark.Span] = []
    /// Files that the engine was asked for.
    private var wanted: Set<ContentHash> = []
    private var lacking: [ContentHash: String] = [:]
    private var damaged = 0
    private var hasWaiting = false

    private init(_ store: LogStore, _ source: SyncState, refusal: String?) {
        (self.store, self.source, self.refusal) = (store, source, refusal)
    }

    /// Asks for the repair. Throws for a graph that isn't synced, and during
    /// maintenance. A graph that is paused, or waits for a move or a merge, is for the
    /// caller to refuse.
    /// - Parameter configured: the place that the graph's configuration names, or nil if
    ///   it has none. An engine looks only where that is the graph's own.
    /// - Parameter oldPath: where the graph was, if a move or a merge of it still waits there. Then it
    ///   can't be configured here.
    public static func begin(
        _ store: LogStore, configured: GraphPlace?, oldPath: String? = nil
    ) async throws -> LastLook {
        let source = try await store.syncState()
        var refusal: String?
        if source.isRetired {
            refusal = LogStoreError.retiredDevice.description
        } else if source.mode == .synced, source.remote == nil {
            refusal = "This graph's database doesn't say which bucket it syncs with (no-remote)"
        } else if source.mode == .synced, configured != source.place {
            if let oldPath {
                refusal = "Nothing can look there now, since a move or a merge of this graph waits at "
                    + "\(oldPath), where it was. If the directory is moved back there, that goes on, "
                    + "as it was asked for (move-pending)"
            } else {
                let reason = configured == nil
                    ? "syncing isn't set up for this graph on this device (not-configured)"
                    : "the sync configuration names another place for this directory (remote-changed)"
                // Without a bucket, it would leave an entry that names another one as it is.
                let add = shellCommand(
                    "ge sync add", shellQuoted(store.directory.path),
                    at: configured == nil ? nil : source.remote)
                refusal = "Nothing can look there now, since \(reason). To look there first, answer "
                    + "no, sync the graph there with \(add), and then try again"
            }
        } else {
            try await store.requestRepair()
        }
        return LastLook(store, source, refusal: refusal)
    }

    /// Looks at what the engine has done, and asks it for the next files.
    public func advance() async throws -> Progress {
        if let refusal { return .ended(try await giveUp(refusal)) }
        let state = try await store.syncState()
        guard state.isPlace(of: source) else { throw LogStoreError.lookAgain }
        if state.isRetired {
            return .ended(try await giveUp(LogStoreError.retiredDevice.description))
        }
        if state.repair != nil {
            // Then everything there is read. What isn't sent is here, so it goes to the new bucket.
            let isRest = try await store.activity().held?.isRestOfRepair == true
            guard state.repair == .sending, isRest else { return .waiting(problem: state.lastError) }
        }
        while true {
            let wants = try await wantsOfFiles()
            for hash in wanted {
                // After any other error, such as a lost connection, the engine tries again.
                if let want = wants[hash], want.reasons.contains(.client), !want.isHopeless {
                    continue
                }
                wanted.remove(hash)
                lacking[hash] = wants[hash]?.error ?? store.blobs.problem(of: hash)
            }
            if !wanted.isEmpty {
                let failure = wanted.lazy.compactMap { wants[$0]?.error }.first
                return .waiting(problem: failure ?? state.lastError)
            }
            guard let more = try await readLog() else { return .ended(try await report(nil)) }
            for (hash, problem) in more {
                // The user may be able to help with one that can't be read, and learns of it at once.
                if problem == ContentStore.isMissing {
                    wanted.insert(hash)
                } else {
                    lacking[hash] = problem
                }
            }
            if !wanted.isEmpty { try await store.want(wanted) }
        }
    }

    private func wantsOfFiles() async throws -> [ContentHash: BlobWant] {
        if wanted.isEmpty { return [:] }
        return Dictionary(uniqueKeysWithValues: try await store.wants().map { ($0.hash, $0) })
    }

    /// Ends the look with what is known, for a user who doesn't want to wait.
    /// - Parameter reason: why it isn't done, as a sentence with a code.
    public func giveUp(_ reason: String) async throws -> LeavingReport {
        let wants = try await wantsOfFiles()
        for hash in wanted { lacking[hash] = wants[hash]?.error ?? ContentStore.isMissing }
        wanted = []
        while let more = try await readLog() { lacking.merge(more) { old, _ in old } }
        return try await report(reason)
    }

    /// Reads the next changes, also those that have come since the look began.
    /// - Returns: the files of them that aren't here, or nil at the end.
    private func readLog() async throws -> [ContentHash: String]? {
        try Task.checkCancellation()
        if unread.isEmpty { (unread, mark) = try await store.arrivals(since: mark) }
        guard let span = unread.first else { return nil }
        let found = try await store.filesInLog(after: span.last, through: span.newest)
        if let next = found.next { unread[0].last = next } else { unread.removeFirst() }
        damaged += found.damaged.count
        hasWaiting = hasWaiting || found.hasWaiting
        var problems: [ContentHash: String] = [:]
        for hash in found.files.keys where lacking[hash] == nil {
            problems[hash] = store.blobs.problem(of: hash)
        }
        return problems
    }

    private func report(_ unfinished: String?) async throws -> LeavingReport {
        // Some can have come since.
        for hash in lacking.keys where store.blobs.problem(of: hash) == nil { lacking[hash] = nil }
        var report = LeavingReport(
            remote: source.remote, unfinished: unfinished, hasWaitingChanges: hasWaiting,
            damagedChanges: damaged, files: lacking, waiting: try await store.activity().held,
            mark: mark)
        try await store.complete(&report)
        return report
    }

    /// Waits until the engine is done, no engine runs, or nothing has got on for too
    /// long while there is a problem. To be called once.
    /// - Parameter patience: an engine tries again 30 seconds after a failure, and
    ///   then after a minute.
    /// - Parameter onProblem: called when what the engine says is wrong changes.
    public func run(
        patience: Duration = .seconds(100), onProblem: @Sendable (String?) -> Void = { _ in }
    ) async throws -> LeavingReport {
        var problem: String?
        let wait = try await LogStore.waitForEngine(of: store, patience: patience) {
            let progress = try await advance()
            if case .waiting(let now) = progress, now != problem {
                onProblem(now)
                problem = now
            }
            return (progress, wanted)
        }
        switch wait {
        case .ended(let report): return report
        case .tooLong(let problem): return try await giveUp(problem)
        case .noEngine:
            return try await giveUp(
                "Sync isn't running, so nothing can look into the bucket: the sync service is "
                    + "stopped, or the graph is paused or not configured (sync-service-not-running)")
        }
    }
}

extension BlobWant {
    /// Whether the last attempt has shown that the bucket doesn't have the content.
    fileprivate var isHopeless: Bool {
        ["(blob-not-in-remote)", "(blob-damaged)"].contains { error?.contains($0) == true }
    }
}

extension ContentStore {
    fileprivate static let isMissing = "This device doesn't have it (blob-missing)"

    /// Why the file isn't here for others to get, or nil if it is.
    fileprivate func problem(of hash: ContentHash) -> String? {
        do {
            return try isIntact(hash) ? nil : Self.isMissing
        } catch {
            return describe(error)
        }
    }
}

/// How far someone has read the log of a database.
package struct LogMark: Sendable, Equatable {
    package init() {}
    var newest: Int64 = 0
    /// Those that were only named. They keep their numbers when they arrive.
    var named: Set<Int64> = []

    /// The changes after `last`, up to `newest`.
    struct Span: Sendable, Equatable { var last: Int64, newest: Int64 }
}

extension LogStore {
    /// The changes that have come since, and the mark for the next call.
    func arrivals(since old: LogMark) throws -> ([LogMark.Span], LogMark) {
        try read {
            var now = LogMark()
            now.newest = try syncState().newestChange
            // A change is only named when it gets its number, or never. The engine asks at each
            // change of the database, and to look at all of them would read the whole log.
            let named = "[\(old.named.map(String.init).joined(separator: ","))]"
            now.named = Set(
                try db.rows(
                    """
                    SELECT n FROM change WHERE n > ? AND state = 0
                    UNION ALL
                    SELECT n FROM json_each(?) JOIN change ON n = value WHERE state = 0
                    """, [old.newest, named]
                ).map { $0.int(0) })
            var spans = old.named.subtracting(now.named).sorted()
                .map { LogMark.Span(last: $0 - 1, newest: $0) }
            if now.newest > old.newest {
                spans.append(LogMark.Span(last: old.newest, newest: now.newest))
            }
            return (spans, now)
        }
    }

    /// Adds what the database knows at this moment.
    fileprivate func complete(_ report: inout LeavingReport) throws {
        try read {
            let missing = try changesNobodyHas()
            (report.missing, report.missingChanges) = (missing.changes, missing.count)
            report.writers = try writers(of: missing)
            report.unusable = try tables.unusableObjects()
            report.nodes = try tables.nodes(with: Set(report.files.keys))
            let own = try tables.deviceID()
            report.otherDevices = try devices()
                .filter { $0.device != own && $0.retired == nil }
                .map { try tables.label(of: $0.device) }
        }
    }

    /// Whether the graph has got something since the look that may lack more than
    /// the report says: other devices go on writing while the user decides. To be
    /// asked once no engine runs any more.
    public func hasChanged(since report: LeavingReport) throws -> Bool {
        let (missing, unusable) = try read {
            (try changesNobodyHas().changes, try tables.unusableObjects())
        }
        if !missing.subtracting(report.missing).isEmpty || !unusable.isSubset(of: report.unusable) {
            return true
        }
        for span in try arrivals(since: report.mark).0 {
            var next: Int64? = span.last
            while let from = next {
                let found = try filesInLog(after: from, through: span.newest)
                if !found.damaged.isEmpty || found.hasWaiting && !report.hasWaitingChanges {
                    return true
                }
                for hash in found.files.keys
                where report.files[hash] == nil && blobs.problem(of: hash) != nil { return true }
                next = found.next
            }
        }
        return false
    }
}
