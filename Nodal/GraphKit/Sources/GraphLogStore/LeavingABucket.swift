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
    /// Objects with changes that can't be read. Notices name them.
    public var unreadableSegments = 0
    /// Whether a newer program wrote something there that this one can't read.
    public var needsUpgrade = false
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

    /// For `hasChanged`: the newest change then, and those that were only named.
    var newest: Int64 = 0
    var named: Set<Int64> = []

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
            lines.append(
                "\(count(unreadableSegments, "object")) in the bucket can't be read, and changes "
                    + "in them may stay behind. The notices name them (invalid-segment).")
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
        if !otherDevices.isEmpty {
            lines.append(
                "What the graph's other devices (\(otherDevices.joined(separator: ", "))) write to "
                    + "the old bucket from now on doesn't come along.")
        }
        return lines.joined(separator: "\n")
    }
}

/// The look at the old bucket before a graph leaves it
/// (docs/storage-sync-next/rebuilding-and-recovery.md, Moving a graph): the repair
/// there, and the download of every file that a change names and this device lacks.
/// The graph's engine does the work, in whatever process it runs. This asks it
/// through the database, and can be begun again at any time.
///
/// `run` waits for the engine. A test or harness calls `advance` between the
/// engine's cycles instead.
public actor LastLook {
    public enum Progress: Sendable, Equatable {
        /// The engine isn't done. It goes on trying if there is a problem.
        case waiting(problem: String?)
        case ended(LeavingReport)
    }

    private let store: LogStore
    /// The graph when this began.
    private let source: SyncState
    /// Why nothing can be asked of an engine.
    private let refusal: String?

    /// The newest change when the repair had ended.
    private var newest: Int64?
    /// Where to go on in the log. Nil at its end.
    private var next: Int64? = 0
    /// Files that the engine was asked for.
    private var wanted: Set<ContentHash> = []
    private var lacking: [ContentHash: String] = [:]
    private var damaged = 0
    private var hasWaiting = false

    private init(_ store: LogStore, _ source: SyncState, refusal: String?) {
        (self.store, self.source, self.refusal) = (store, source, refusal)
    }

    /// Asks for the repair. Throws for a graph that isn't synced, and during
    /// maintenance. A paused graph is for the caller to refuse.
    public static func begin(_ store: LogStore) async throws -> LastLook {
        let source = try await store.syncState()
        var refusal: String?
        if source.isRetired {
            refusal = LogStoreError.retiredDevice.description
        } else if source.mode == .synced, source.remote == nil {
            refusal = "This graph's database doesn't say which bucket it syncs with (no-remote)"
        } else {
            try await store.requestRepair(
                of: source.remote ?? SyncRemote(endpoint: "", bucket: "", prefix: ""))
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
        if state.repair != nil { return .waiting(problem: state.lastError) }
        if newest == nil { newest = state.newestChange }
        while true {
            let wants = Dictionary(
                uniqueKeysWithValues: wanted.isEmpty
                    ? [] : try await store.wants().map { ($0.hash, $0) })
            for hash in wanted {
                let want = wants[hash]
                if let want, want.error == nil, want.reasons.contains(.client) { continue }
                wanted.remove(hash)
                if let reason = want?.error ?? store.blobs.problem(of: hash) {
                    lacking[hash] = reason
                }
            }
            if !wanted.isEmpty { return .waiting(problem: state.lastError) }
            guard let more = try await readLog() else { return .ended(try await report(nil)) }
            if !more.isEmpty {
                wanted = Set(more.keys)
                try await store.want(wanted)
            }
        }
    }

    /// Ends the look with what is known, for a user who doesn't want to wait.
    /// - Parameter reason: why it isn't done, as a sentence with a code.
    public func giveUp(_ reason: String) async throws -> LeavingReport {
        if newest == nil { newest = try await store.syncState().newestChange }
        for hash in wanted { lacking[hash] = store.blobs.problem(of: hash) }
        wanted = []
        while let more = try await readLog() { lacking.merge(more) { old, _ in old } }
        return try await report(reason)
    }

    /// Reads the next changes.
    /// - Returns: the files of them that aren't here, or nil at the end.
    private func readLog() async throws -> [ContentHash: String]? {
        try Task.checkCancellation()
        guard let from = next else { return nil }
        let found = try await store.filesInLog(after: from, through: newest!)
        next = found.next
        damaged += found.damaged.count
        hasWaiting = hasWaiting || found.hasWaiting
        var problems: [ContentHash: String] = [:]
        for hash in found.files.keys where lacking[hash] == nil {
            problems[hash] = store.blobs.problem(of: hash)
        }
        return problems
    }

    private func report(_ unfinished: String?) async throws -> LeavingReport {
        var report = LeavingReport(
            remote: source.remote, unfinished: unfinished, hasWaitingChanges: hasWaiting,
            damagedChanges: damaged, files: lacking, newest: newest!)
        try await store.complete(&report)
        return report
    }

    /// Waits until the engine is done, no engine runs, or nothing has changed for too
    /// long while there is a problem. To be called once.
    /// - Parameter patience: an engine tries again 30 seconds after a failure, and
    ///   then after a minute.
    /// - Parameter onProblem: called when what the engine says is wrong changes.
    public func run(
        patience: Duration = .seconds(100), onProblem: @Sendable (String?) -> Void = { _ in }
    ) async throws -> LeavingReport {
        enum Event { case changed, noEngine, tooLong }
        let (events, event) = AsyncStream.makeStream(of: Event.self)
        let changes = await store.changes()
        let directory = store.directory
        let watches = [
            Task {
                for await _ in changes { event.yield(.changed) }
            },
            Task {
                repeat {
                    try await EngineLock.waitUntilFree(graph: directory)
                    // Another one may be about to take over.
                    try await Task.sleep(for: .seconds(1))
                } while try EngineLock.isHeld(graph: directory)
                event.yield(.noEngine)
            },
        ]
        var alarm: Task<Void, any Error>?
        defer {
            for watch in watches { watch.cancel() }
            alarm?.cancel()
        }
        var problem: String?
        event.yield(.changed)
        for await next in events {
            switch next {
            case .noEngine:
                return try await giveUp(
                    "The sync service isn't running, so nothing can look into the bucket "
                        + "(sync-service-not-running)")
            case .tooLong:
                if let problem { return try await giveUp(problem) }
            case .changed:
                switch try await advance() {
                case .ended(let report): return report
                case .waiting(let now):
                    if now != problem { onProblem(now) }
                    problem = now
                }
                alarm?.cancel()
                alarm = problem == nil ? nil : Task {
                    try await Task.sleep(for: patience)
                    event.yield(.tooLong)
                }
            }
        }
        throw CancellationError()
    }
}

extension ContentStore {
    /// Why the file isn't here for others to get, or nil if it is.
    fileprivate func problem(of hash: ContentHash) -> String? {
        do {
            return try isIntact(hash) ? nil : "This device doesn't have it (blob-missing)"
        } catch {
            return "\(error)"
        }
    }
}

extension LogStore {
    /// Adds what the database knows.
    fileprivate func complete(_ report: inout LeavingReport) throws {
        try read {
            let missing = try recordedMissingChanges()
            report.missingChanges = missing.count - missing.held
            report.writers = try writers(of: missing)
            report.unreadableSegments = try tables.notices(.invalidSegment)
                .count { $0.contains("(invalid-segment)") }
            report.needsUpgrade = try tables.notices(.upgradeNeeded)
                .contains { $0 != NoticeKind.upgradeNeeded.line(Self.changesWait) }
            report.nodes = try tables.nodes(with: Set(report.files.keys))
            let own = try tables.deviceID()
            report.otherDevices = try devices()
                .filter { $0.device != own && $0.retired == nil }
                .map { try tables.label(of: $0.device) }
            report.named = try namedChanges()
        }
    }

    private func namedChanges() throws -> Set<Int64> {
        Set(try db.rows("SELECT n FROM change WHERE state = 0").map { $0.int(0) })
    }

    /// Whether the graph has got something since the look that may lack more than
    /// the report says: other devices go on writing while the user decides. To be
    /// asked once no engine runs any more.
    public func hasChanged(since report: LeavingReport) throws -> Bool {
        if try read(namedChanges) != report.named { return true }
        let newest = try syncState().newestChange
        var next: Int64? = report.newest
        while let from = next {
            let found = try filesInLog(after: from, through: newest)
            if !found.damaged.isEmpty || found.hasWaiting && !report.hasWaitingChanges {
                return true
            }
            for hash in found.files.keys
            where report.files[hash] == nil && blobs.problem(of: hash) != nil { return true }
            next = found.next
        }
        return false
    }
}
