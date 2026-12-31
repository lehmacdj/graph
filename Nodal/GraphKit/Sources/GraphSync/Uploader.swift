import Foundation
import GraphEncryption
import GraphLog
import GraphLogStore
import GraphStore

/// Uploads segments of changes, each once the files that they name are uploaded
/// (docs/storage-sync-next/discovery-and-upload.md, Upload). One of these lives
/// as long as its engine runs.
///
/// Only for a key that is known to be the graph's (see `KeyFinder`).
actor Uploader {
    let remote: RemoteGraph
    let store: LogStore
    let files: FileUploads
    private let discovery: Discovery
    private let options: EngineOptions

    /// This device's status as it was last read or written.
    private struct OwnStatus {
        /// Nil if there is none.
        var etag: ETag?
        /// Nil also if it is junk.
        var content: DeviceStatus?
        /// Without a usable status, the last position that could be read in the log,
        /// so that others who had read that far don't miss what comes next.
        var count: UInt64
    }

    /// Nil if it has to be read (again).
    private var own: OwnStatus?
    /// Whether the directory lists this device.
    private var isListed = false
    /// When the status was last compared with what it would be, and the version
    /// of the database then.
    private var compared: (at: ContinuousClock.Instant, version: [Int64])?
    /// The changes that the last upload kept back for a reason of their own, each
    /// with a notice.
    private(set) var heldBack: Set<Int64> = []

    /// A change that couldn't be sent. Whatever else is sent meanwhile, it isn't
    /// tried before its own time.
    private struct FailedChange {
        /// For the notice.
        var name: String
        var reason: String
        /// The bucket couldn't be reached, which isn't about this change.
        var isTemporary: Bool
        var failures = 0
        var retry: ContinuousClock.Instant
    }
    /// By their numbers, until they are sent.
    private var failed: [Int64: FailedChange] = [:]
    /// When the first of those that the last `send` kept back is to be tried again.
    private(set) var nextRetry: ContinuousClock.Instant?
    /// Why segments failed that can work the next time.
    var problems: [any Error] {
        var reasons: Set<String> = []
        return failed.sorted { $0.key < $1.key }.map(\.value)
            .filter { $0.isTemporary && reasons.insert($0.reason).inserted }
            .map { SegmentRefused(reason: $0.reason, isTemporary: true) }
    }
    /// The size of the changes that the last `send` kept back or that wait for files.
    private(set) var sizeLeftOut: Int64 = 0

    init(
        remote: RemoteGraph, store: LogStore, files: FileUploads, discovery: Discovery,
        options: EngineOptions
    ) {
        self.remote = remote
        self.store = store
        self.files = files
        self.discovery = discovery
        self.options = options
    }

    // MARK: Sending changes

    /// What came of an upload.
    struct Report: Sendable, Equatable {
        var sent = 0
        /// Changes that are kept back, each with a notice, to be tried again.
        var heldBack = 0
        /// Changes that wait for files. `files` tries these again by itself.
        var waitingForFiles = 0
        /// Whether changes are left that weren't tried, since the bucket seems out of reach.
        var isCutShort = false
    }

    /// The status is written at least after so many segments or changes, so that
    /// a long upload becomes visible bit by bit.
    static let segmentsPerStatus = 16
    static let changesPerStatus = 50_000
    /// After so many segments that failed one after the other, the bucket seems out of reach.
    static let failuresInARow = 3

    /// Uploads every change that isn't sent when it begins, and announces them,
    /// so that it ends also while a program goes on writing. Those whose files
    /// aren't settled are left out, and `files` learns what they need. Whatever
    /// stops it in between, the changes are still marked as not sent, and the
    /// next call sends them again after the count that the status has then. What
    /// is in the bucket already stays there, which does no harm.
    /// - Parameter isAsked: whether a person asks, so that those that failed are tried once more
    ///   although their waits aren't over.
    func send(isAsked: Bool = false) async throws -> Report {
        let newest = try await store.unsentChanges().newest
        await files.willSend(through: newest)
        var isAsked = isAsked
        return try await whileStatusChanges {
            defer { isAsked = false }
            return try await sendOnce(through: newest, isAsked: isAsked)
        }
    }

    /// Whether changes wait since they failed.
    var hasFailures: Bool { !failed.isEmpty }

    /// Forgets the waits after failures.
    func retryNow() {
        for change in failed.keys {
            (failed[change]!.failures, failed[change]!.retry) = (0, options.now())
        }
    }

    /// What a repair finds in the bucket may have settled them.
    func forgetFailures() { (failed, heldBack) = ([:], []) }

    private func keepBack(
        _ change: Int64, _ name: String, _ reason: String, isTemporary: Bool = false
    ) {
        let now = options.now()
        var (failures, retry) = failed[change].map { ($0.failures, $0.retry) } ?? (0, now)
        // One that was tried before its time, since a person asks, keeps its wait.
        if retry <= now {
            // 30 seconds, doubling up to an hour.
            retry = now + .seconds(min(30 * (1 << min(failures, 7)), 3_600))
            failures += 1
        }
        failed[change] = FailedChange(
            name: name, reason: reason, isTemporary: isTemporary, failures: failures, retry: retry)
    }

    private func sendOnce(through newest: Int64, isAsked: Bool) async throws -> Report {
        var report = Report()
        guard try await store.syncState().mayUpload else { return report }
        var position = try await statusToReplace().count
        // Nothing goes up if not all of it can, since no status could announce the rest.
        guard try await store.unsentCount(through: newest) <= Int64.max - Int64(position) else {
            throw LogStoreError.positionsUsedUp
        }
        var last: Int64 = 0
        var known = await files.snapshot()
        var waiting = known.waiting
        let now = options.now()
        var heldBack = isAsked ? [] : Set(failed.filter { $0.value.retry > now }.keys)
        var skipped = waiting.union(heldBack)
        var sent: [SentSegment] = []
        var missing: Set<ContentHash> = []
        var failures = 0
        let file = options.cache.appending(path: "plaintext-\(UUID().uuidString)")
        defer { unlink(file.path) }
        while true {
            let (segment, more) = try await store.nextSegment(
                after: last, through: newest, at: position + 1, skipping: skipped,
                settled: known.settled, file: file)
            for change in more {
                skipped.insert(change.change)
                if change.blobs.isEmpty {
                    keepBack(change.change, change.name, change.reason)
                    heldBack.insert(change.change)
                } else {
                    waiting.insert(change.change)
                    try await files.add(change.change, waitingFor: change.blobs)
                }
            }
            guard let segment else { break }
            // A client may have asked for a repair meanwhile.
            guard try await store.syncState().mayUpload else { return report }
            let returned = await files.returned(
                among: segment.blobs.intersection(known.missing))
            if !returned.isEmpty {
                // Prepare it again, without the changes that name them.
                known.settled.subtract(returned)
                known.missing.subtract(returned)
                continue
            }
            await files.forget(segment.blobs)
            do {
                sent.append(SentSegment(
                    positions: segment.positions, tag: try await upload(segment),
                    changes: segment.changes))
                missing.formUnion(segment.blobs.intersection(known.missing))
                position = segment.positions.upperBound
                failures = 0
                for change in segment.changes { failed[change] = nil }
            } catch let refused as SegmentRefused {
                for change in segment.changes {
                    keepBack(
                        change, try await store.changeID(change).hex, refused.reason,
                        isTemporary: refused.isTemporary)
                    heldBack.insert(change)
                }
                failures = refused.isTemporary ? failures + 1 : 0
                report.isCutShort = failures == Self.failuresInARow
            }
            if report.isCutShort { break }
            last = segment.changes.last!
            if sent.count >= Self.segmentsPerStatus
                || sent.reduce(0, { $0 + $1.changes.count }) >= Self.changesPerStatus
            {
                report.sent += try await announce(sent, missing)
                (sent, missing) = ([], [])
            }
        }
        if !sent.isEmpty { report.sent += try await announce(sent, missing) }
        report.heldBack = heldBack.count
        waiting.subtract(heldBack)
        report.waitingForFiles = waiting.count
        nextRetry = heldBack.compactMap { failed[$0]?.retry }.min()
        sizeLeftOut = try await store.size(of: heldBack.union(waiting))
        var reasons = Dictionary(
            failed.values.filter { !$0.isTemporary }.map { ($0.name, $0.reason) },
            uniquingKeysWith: { one, _ in one })
        for (change, reason) in known.blocked {
            reasons[try await store.changeID(change).hex] = reason
        }
        try await setNotices(reasons)
        self.heldBack = heldBack.filter { failed[$0]?.isTemporary != true }
            .union(known.blocked.keys)
        return report
    }

    /// Writes the status that announces these segments, and records that their
    /// changes are sent.
    /// - Returns: how many changes that are.
    private func announce(
        _ sent: [SentSegment], _ missing: Set<ContentHash>
    ) async throws -> Int {
        guard try await store.syncState().mayUpload else { return 0 }
        let old = try await statusToReplace()
        let changes = sent.flatMap(\.changes)
        var status = try await status(over: old, announcing: changes)
        status.count = sent.last!.positions.upperBound
        try await write(status)
        try await store.recordSent(
            sent, in: DeviceRecord(status, seen: Date()), after: old.count, missing: missing)
        return changes.count
    }

    private func setNotices(_ heldBack: [String: String]) async throws {
        // The store keeps 50 notices of all kinds.
        let shown = heldBack.sorted { $0.key < $1.key }.prefix(20).map {
            "the change \($0.key) isn't syncing: \($0.value)"
        }
        let others = heldBack.count - shown.count
        try await store.setNotices(
            .uploadBlocked,
            shown + (others > 0 ? ["\(others) more changes aren't syncing (upload-blocked)"] : []))
    }

    // MARK: The status

    /// Writes the status if it isn't what it should be: when the engine starts,
    /// when the name has changed, and at most once an hour if the last ids have.
    /// - Parameter always: writes it also if nothing changes, as at the end of a
    ///   repair.
    func updateStatus(always: Bool = false) async throws {
        try await whileStatusChanges { try await updateStatusOnce(always: always) }
    }

    private func updateStatusOnce(always: Bool) async throws {
        let state = try await store.syncState()
        guard state.mayUpload else { return }
        let own = try await statusToReplace()
        let isDue = compared.map {
            options.now() - $0.at >= .seconds(3_600) && $0.version != state.version
        } ?? true
        guard always || isDue || own.content?.name != name else { return }
        let status = try await status(over: own)
        if always || status != own.content {
            try await write(status)
            try await store.record(DeviceRecord(status, seen: Date()))
        }
        compared = (options.now(), state.version)
    }

    /// The bucket has lost this device's status, so the next update writes it
    /// again.
    func statusIsLost() { (own, compared) = (nil, nil) }

    /// What this device's status should be now.
    private func status(
        over old: OwnStatus, announcing changes: [Int64] = []
    ) async throws -> DeviceStatus {
        let device = try await store.deviceID()
        // Without a status, the database still knows what the last one named.
        let known: Set<ChangeID>
        if let content = old.content {
            known = content.lastIDs
        } else {
            known = Set(try await store.devices().first { $0.device == device }?.lastIDs ?? [])
        }
        return DeviceStatus(
            graph: remote.graph, device: device, count: old.count,
            lastIDs: try await store.lastIDs(announcing: changes, keeping: known),
            name: name, program: options.program)
    }

    private var name: String { DeviceStatus.name(from: options.deviceName()) }

    /// Writes that this device is retired, also as its first status, while it is still
    /// joining. Returns if it was retired already. Throws `RetirementUnconfirmed` if it
    /// may be retired, and otherwise it isn't.
    func retire() async throws {
        // Whether an earlier write may have taken effect, also one that was refused.
        let before = try await store.syncState()
        var isUnclear = before.retiring == before.device
        let retired: DeviceStatus
        do {
            retired = try await whileStatusChanges {
                let old = try await statusToReplace()
                isUnclear = false
                var status = try await status(over: old)
                status.retired = .init(
                    wall: try await store.syncState().now, by: status.device)
                own = nil  // Nothing may be written over it any more.
                guard case .written = try await remote.writeRetirement(
                    status, over: old.etag,
                    begin: {
                        try await store.beginRetirement(
                            of: before.device, isStopped: options.isStopped)
                    })
                else {
                    isUnclear = true
                    throw StatusHasChanged()
                }
                return status
            }
        } catch is DeviceIsRetired {
            return
        } catch {
            try rethrowCancellation(error)
            throw isUnclear ? RetirementUnconfirmed() : error
        }
        try await store.record(DeviceRecord(retired, seen: Date()))
    }

    /// This device's status, which the next write replaces. Throws if that may
    /// not be written.
    private func statusToReplace() async throws -> OwnStatus {
        let device = try await store.deviceID()
        let found: OwnStatus
        if let own {
            found = own
        } else {
            switch try await remote.status(of: device) {
            case .absent, .unchanged:
                found = OwnStatus(count: try await discovery.readOwnLog())
                isListed = false  // an older bucket may have been copied back
            case .found(let version):
                switch version.content {
                case .valid(let status):
                    // If the count fell, this also makes the engine read the log
                    // again.
                    try await store.record(DeviceRecord(status, seen: version.lastModified))
                    if status.retired != nil { throw DeviceIsRetired() }
                    found = OwnStatus(
                        etag: version.etag, content: status, count: status.count)
                case .junk:
                    found = OwnStatus(
                        etag: version.etag, count: try await discovery.readOwnLog())
                case .newerVersion(let number): throw NewerRemoteFormat.status(number)
                }
            }
            own = found
        }
        if !isListed {
            do {
                try await remote.addToDirectory([device])
            } catch let newer as NewerRemoteFormat {
                // A device with a status was added before its first one.
                if found.etag == nil { throw newer }
            }
            isListed = true
        }
        return found
    }

    private func write(_ status: DeviceStatus) async throws {
        let base = own?.etag
        own = nil  // it isn't known until the answer comes
        guard case .written(let etag) = try await remote.write(status, over: base) else {
            throw StatusHasChanged()
        }
        own = OwnStatus(etag: etag, content: status, count: status.count)
    }

    /// Begins again from what the status says when a write of it was refused. A
    /// copy of this database can have written it, or a device that retires this
    /// one, or this very engine if an answer was lost.
    private func whileStatusChanges<T: Sendable>(
        _ body: () async throws -> T
    ) async throws -> T {
        var attempt = 1
        while true {
            do {
                return try await body()
            } catch let error as StatusHasChanged {
                guard attempt < options.retries.attempts else { throw error }
                try await options.retries.pause(attempt)
                attempt += 1
            }
        }
    }

    // MARK: Segments

    /// Why a segment can't be uploaded now. The others may.
    struct SegmentRefused: Error, Equatable, CustomStringConvertible {
        /// Follows a colon.
        var reason: String
        /// It isn't about the changes, such as a lost connection or a missing permission.
        var isTemporary: Bool
        var description: String { reason }
    }

    func upload(_ segment: PreparedSegment) async throws -> TagPrefix {
        var tagger = remote.keys.segmentTagger
        func name() -> ObjectName {
            .segment(device: segment.device, positions: segment.positions, tag: tagger.tagPrefix)
        }
        // One that fails must not stop all that follow it.
        var usesDisk = false
        do {
            switch segment.content {
            case .data(let content):
                tagger.update(content)
                try await remote.put(.data(try remote.keys.seal(content, as: name())), as: name())
            case .file(let url):
                usesDisk = true
                let file = try LocalFile(url.path, O_RDONLY)
                while case let piece = try file.read(upTo: 1_024 * 1_024), !piece.isEmpty {
                    tagger.update(piece)
                }
                try await remote.putSealed(url, as: name(), cache: options.cache)
            }
        } catch {
            try rethrowCancellation(error)
            // One large change can also be too large for the disk here.
            throw SegmentRefused(
                reason: describe(error),
                isTemporary: (error as? ObjectStoreError).map { !$0.isAboutTheSize } ?? !usesDisk)
        }
        return tagger.tagPrefix
    }
}

/// The bucket shows this device as retired.
struct DeviceIsRetired: Error, CustomStringConvertible {
    var description: String {
        "This device was retired from the graph, so it no longer syncs. It can rejoin as a new "
            + "device with ge sync rejoin (device-retired)"
    }
}

/// Somebody else wrote this device's status again and again.
struct StatusHasChanged: Error, CustomStringConvertible {
    var description: String {
        "Another program keeps writing this device's status in the bucket, perhaps a copy of this "
            + "graph on another device. The engine tries again later (status-changed)"
    }
}
