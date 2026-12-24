import Foundation
import GraphEncryption
import GraphLog
import GraphLogStore
import GraphStore

/// Finds what is new in the bucket, and brings it into the database
/// (docs/storage-sync-next/discovery-and-upload.md, Discovery). One of these
/// lives as long as its engine runs. What it remembers, such as the versions of
/// the objects that it read, isn't stored.
///
/// Only for a key that is known to be the graph's (see `KeyFinder`): with
/// another one, a good directory looks like junk and is written over.
actor Discovery {
    private let remote: RemoteGraph
    private let store: LogStore
    private let options: EngineOptions

    /// What a discovery found besides what it recorded.
    struct Report: Sendable, Equatable {
        /// Whether something couldn't be read because a newer program wrote it.
        var needsUpgrade = false
        /// Objects that couldn't be read now, and why; the first few. The next
        /// discovery tries again.
        var failures: [String: String] = [:]
        var failureCount = 0
        /// Whether a complete listing is due and couldn't be finished.
        var isListingUnfinished = false

        fileprivate mutating func fail(_ object: String, _ error: any Error) {
            failureCount += 1
            if failures.count < 5 { failures[object] = "\(error)" }
        }
    }

    private struct Directory {
        var etag: ETag
        /// Nil if it is of a version that this program doesn't know.
        var devices: Set<DeviceID>?
    }

    private var directory: Directory?
    private var statuses: [DeviceID: (etag: ETag, needsUpgrade: Bool)] = [:]
    /// Counts listings and rounds of fetching.
    private var counter: Int64 = 0
    /// When all logs were listed for a complete listing that isn't finished.
    private var listedAll: ContinuousClock.Instant?
    /// Whether that showed a format that this program doesn't know.
    private var foundNewerFormat = false
    /// Names in the bucket that nothing should have, as they were reported.
    private var reportedNames: Set<String> = []

    init(remote: RemoteGraph, store: LogStore, options: EngineOptions) {
        self.remote = remote
        self.store = store
        self.options = options
    }

    /// Reads the directory, the statuses, and what they announce. Once a day it
    /// also lists and reads everything.
    func run() async throws -> Report {
        try await store.prepareListings()
        var report = Report()
        let isListingDue = try await store.syncState().isListingDue
        var devices = try await readDirectory(&report)
        var mustList = isListingDue
            && listedAll.map { options.now() - $0 >= .seconds(86_400) } ?? true
        let isFresh = mustList
        if mustList {
            listedAll = nil
            do {
                devices.formUnion(try await listDevicesAndFormats())
            } catch {
                try note(error, of: "the listing of devices and formats", in: &report)
                mustList = false
            }
        }
        try await readStatuses(devices, all: isListingDue, &report)
        if try await store.syncState().isRetired { return report }
        if mustList {
            do {
                try await listAll()
            } catch {
                try note(error, of: "the listing of all logs", in: &report)
            }
        }
        try await readLogs(&report)
        if isListingDue {
            report.isListingUnfinished = true
            if listedAll != nil { try await finishListing(isFresh: isFresh, &report) }
        }
        return report
    }

    /// One object that fails doesn't stop the others, but a stop does.
    private func note(_ error: any Error, of object: String, in report: inout Report) throws {
        try rethrowCancellation(error)
        report.fail(object, error)
    }

    // MARK: Devices

    /// - Returns: the devices whose statuses are to be read.
    private func readDirectory(_ report: inout Report) async throws -> Set<DeviceID> {
        let known = Set(try await store.devices().map(\.device)).union([try await store.deviceID()])
        switch try await remote.directory(unless: directory?.etag) {
        case .unchanged: break
        case .absent: directory = nil
        case .found(let version):
            switch version.content {
            case .valid(let content):
                directory = Directory(etag: version.etag, devices: content.devices)
            case .newerVersion: directory = Directory(etag: version.etag)
            case .junk: directory = nil
            }
        }
        do {
            guard let directory else { return try await remote.addToDirectory(known) }
            if let devices = directory.devices {
                if devices.isSuperset(of: known) { return devices }
                // The next discovery reads the version that this writes.
                return try await remote.addToDirectory(known)
            }
        } catch is NewerRemoteFormat {}
        // Go on with the devices that this one knows.
        report.needsUpgrade = true
        try await store.addNotice(
            .upgradeNeeded,
            "a newer version of the program changed the list of the graph's devices, so new "
                + "devices aren't seen until this program is updated (upgrade-needed)")
        return known
    }

    /// - Parameter all: whether to read those of retired devices too whose logs
    ///   have been read to the end.
    private func readStatuses(
        _ devices: Set<DeviceID>, all: Bool, _ report: inout Report
    ) async throws {
        let finished = all ? [] : try await store.finishedDevices()
        for device in devices.subtracting(finished).sorted() {
            do {
                try await readStatus(device)
            } catch {
                try note(error, of: ObjectName.status(device).path, in: &report)
            }
            if statuses[device]?.needsUpgrade == true { report.needsUpgrade = true }
        }
    }

    private func readStatus(_ device: DeviceID) async throws {
        switch try await remote.status(of: device, unless: statuses[device]?.etag) {
        case .unchanged: return
        case .absent: statuses[device] = nil
        case .found(let version):
            switch version.content {
            case .valid(let status):
                try await store.record(DeviceRecord(status, seen: version.lastModified))
                statuses[device] = (version.etag, false)
            case .newerVersion:
                statuses[device] = (version.etag, true)
                try await store.addNotice(
                    .upgradeNeeded,
                    "the status of device \(device.hex) was written by a newer version, so its "
                        + "changes wait for an update of this program (upgrade-needed)")
            case .junk(let reason):
                statuses[device] = (version.etag, false)
                try await store.addNotice(
                    .invalidDeviceStatus,
                    "the status of device \(device.hex) in the remote can't be used, so its new "
                        + "changes aren't seen at once: \(reason) (invalid-device-status)")
            }
        }
    }

    // MARK: Logs

    /// Lists the logs that have announced something new, and reads everything
    /// that waits.
    private func readLogs(_ report: inout Report) async throws {
        var listed: [LogStore.UnreadLog] = []
        for log in try await store.unreadLogs() {
            do {
                try await list(log.device, above: log.readTo, upTo: log.count)
                listed.append(log)
            } catch {
                try note(error, of: "the listing of ops/v1/\(log.device.hex)/", in: &report)
            }
        }
        try await fetchAll(&report)
        try await store.finishReading(listed)
    }

    private func list(
        _ device: DeviceID, above position: UInt64, upTo end: UInt64?
    ) async throws {
        counter += 1
        let listing = counter
        var otherNames: [String] = []
        try await remote.forEachSegmentPage(of: device, above: position) { segments, others in
            try await store.add(segments, listing: listing, upTo: end)
            otherNames += others.prefix(Self.namesShown)
        }
        try await store.finishListing(listing, of: device, above: position)
        try await report(otherNames, .invalidSegment)
    }

    static let namesShown = 5

    /// Reports names that nothing should have, once.
    private func report(_ names: [String], _ kind: NoticeKind) async throws {
        for name in names.prefix(Self.namesShown) where reportedNames.count < 100 {
            guard reportedNames.insert(name).inserted else { continue }
            try await store.addNotice(
                kind,
                "the object \(remote.root)\(name) in the bucket has a name that nothing of this "
                    + "graph has, and was skipped (unknown-object-name)")
        }
    }

    // MARK: Fetching

    /// The most memory that the segments in flight take together. One is always
    /// fetched, whatever it takes.
    static let memoryLimit: Int64 = 32 * 1_024 * 1_024
    /// After so many failures in a row, the bucket can't be reached.
    static let failuresInARow = 20
    /// How long a log is listed again whose listed segments are gone.
    static let relistingTime = Duration.seconds(30)

    /// Fetches everything that waits. A segment that is gone was merged into
    /// another one, so its log is listed again.
    private func fetchAll(_ report: inout Report) async throws {
        let start = options.now()
        for attempt in 0..<30 {
            let gone = try await fetch(&report)
            if gone.isEmpty { return }
            if attempt > 0 {
                guard options.now() - start < Self.relistingTime else { break }
                try await options.sleep(.seconds(1))
            }
            for (device, last) in gone {
                do {
                    // What holds the changes now ends there or later.
                    try await list(device, above: last - 1, upTo: nil)
                } catch {
                    try note(error, of: "the listing of ops/v1/\(device.hex)/", in: &report)
                }
            }
        }
        report.fail("ops/v1/", RemoteChangesTooFast())
    }

    /// Fetches each segment that waits once, several at a time, and stores them
    /// one after the other.
    /// - Returns: the logs in which some are gone, each with the lowest position
    ///   at which one of them ends.
    private func fetch(_ report: inout Report) async throws -> [DeviceID: UInt64] {
        counter += 1
        let round = counter
        var gone: [DeviceID: UInt64] = [:]
        var failuresInARow = 0
        try await withThrowingTaskGroup(
            of: (RemoteSegment, Result<RemoteGraph.SegmentReading, any Error>).self
        ) { group in
            // One that has to wait until there is room for it.
            var next: RemoteSegment?
            var (inFlight, memory) = (0, Int64(0))
            while true {
                while inFlight < options.fetchesInFlight, failuresInARow < Self.failuresInARow {
                    if next == nil { next = try await store.nextListed(round: round) }
                    guard let segment = next,
                        inFlight == 0 || memory + Self.memory(for: segment) <= Self.memoryLimit
                    else { break }
                    next = nil
                    inFlight += 1
                    memory += Self.memory(for: segment)
                    group.addTask { [remote, options] in
                        do {
                            return (
                                segment,
                                .success(try await remote.fetch(segment, cache: options.cache)))
                        } catch {
                            return (segment, .failure(error))
                        }
                    }
                }
                guard let (segment, reading) = try await group.next() else { return }
                do {
                    if try await take(segment, try reading.get()) {
                        failuresInARow = 0
                    } else {
                        let last = segment.positions.upperBound
                        gone[segment.device] = min(gone[segment.device] ?? last, last)
                    }
                } catch {
                    try rethrowCancellation(error)
                    if try await store.noteFailure(of: segment, isJunk: error is JunkObject) {
                        try await reportInvalid(segment, "\(error)")
                    } else {
                        report.fail(segment.name.path, error)
                        failuresInARow += 1
                    }
                }
                inFlight -= 1
                memory -= Self.memory(for: segment)
            }
        }
        return gone
    }

    /// Its envelope and its plaintext, or as much of them as is in memory at a
    /// time.
    private static func memory(for segment: RemoteSegment) -> Int64 {
        2 * min(max(segment.size, 0), RemoteGraph.partSize)
    }

    /// Stores what was fetched. Throws if it is to be fetched again.
    /// - Returns: false if the segment is gone.
    private func take(
        _ segment: RemoteSegment, _ reading: RemoteGraph.SegmentReading
    ) async throws -> Bool {
        switch reading {
        case .absent: return false
        case .junk(let junk): throw junk
        case .opened(let content):
            switch try await store.receive(
                segment: content.source(), of: segment.device, positions: segment.positions,
                tag: segment.tag)
            {
            case .valid(let lists):
                try await store.setListedAsRead(segment, lists: lists)
            case .newerVersion:
                try await store.setListed(segment, .newer)
                try await store.addNotice(
                    .upgradeNeeded,
                    "changes in the remote were written by a newer version, and wait for an update "
                        + "of this program (upgrade-needed)")
            case .invalid(let reason):
                try await store.setListed(segment, .invalid)
                try await reportInvalid(segment, reason)
            }
            return true
        }
    }

    private func reportInvalid(_ segment: RemoteSegment, _ reason: String) async throws {
        try await store.addNotice(
            .invalidSegment,
            "the object \(remote.key(segment.name)) can't be used: \(reason). Delete it in the "
                + "bucket, then run ge sync repair on every device (invalid-segment)")
    }

    // MARK: The complete listing

    /// Lists the statuses, and the formats that the bucket holds.
    /// - Returns: the devices that have a status.
    private func listDevicesAndFormats() async throws -> Set<DeviceID> {
        foundNewerFormat = false
        let folders = try await remote.store.listAll(prefix: remote.root, delimiter: "/")
            .commonPrefixes.map { String($0.dropFirst(remote.root.count)) }
        if !Set(folders).isSubset(of: ["ops/", "blobs/", "devices/", "snapshots/"]) {
            foundNewerFormat = true
        }
        for folder in ["ops/", "blobs/", "devices/"] {
            let prefix = remote.root + folder
            for version in try await remote.store.listAll(prefix: prefix, delimiter: "/")
                .commonPrefixes
            {
                let name = version.dropFirst(prefix.count).dropLast()
                if name.first == "v", let number = Int(name.dropFirst()), number > 1 {
                    foundNewerFormat = true
                }
            }
        }
        if foundNewerFormat {
            try await store.addNotice(
                .upgradeNeeded,
                "the remote holds data of a newer version of the program. Until this one is "
                    + "updated, it can't tell whether something is missing (upgrade-needed)")
        }
        let (devices, otherNames) = try await remote.devicesWithStatus()
        try await report(otherNames, .invalidDeviceStatus)
        if let listed = directory?.devices, !listed.isSuperset(of: devices) {
            // The next discovery reads the version that this writes.
            _ = try await remote.addToDirectory(devices)
        }
        return devices
    }

    /// Lists every log, also of devices without a status, and segments that no
    /// status announces.
    private func listAll() async throws {
        listedAll = nil
        counter += 1
        let listing = counter
        var otherNames: [String] = []
        try await remote.forEachSegmentPage(of: nil) { segments, others in
            try await store.add(segments, listing: listing)
            otherNames += others.prefix(Self.namesShown)
        }
        try await store.finishListing(listing)
        listedAll = options.now()
        try await report(otherNames, .invalidSegment)
    }

    /// Compares the bucket with the log once everything in it has been read.
    /// Lists once more before it says that something is missing, so that an
    /// upload in progress doesn't count.
    /// - Parameter isFresh: whether everything was listed in this discovery.
    ///   Otherwise the listing doesn't know what was uploaded since.
    private func finishListing(isFresh: Bool, _ report: inout Report) async throws {
        do {
            if try await store.hasListed(.waiting) { return }
            if !isFresh, try await !listAgain(&report) { return }
            let hasNewerSegments = try await store.hasListed(.newer)
            let needsUpgrade = foundNewerFormat || hasNewerSegments
            var missing = needsUpgrade ? nil : try await store.missingChanges()
            if missing?.isEmpty == false {
                guard try await listAgain(&report) else { return }
                missing = try await store.missingChanges()
            }
            var found: Set<ContentHash> = []
            for blob in try await store.missingFiles() where try await remote.has(blob) {
                found.insert(blob)
            }
            try await store.removeMissingFiles(found)
            try await store.recordListing(
                missing: missing, needsUpgrade: needsUpgrade || report.needsUpgrade)
            listedAll = nil
            report.isListingUnfinished = false
        } catch {
            try note(error, of: "the complete listing", in: &report)
        }
    }

    /// - Returns: whether everything that it showed has been read.
    private func listAgain(_ report: inout Report) async throws -> Bool {
        try await listAll()
        try await fetchAll(&report)
        return try await !store.hasListed(.waiting)
    }
}

/// Of all errors, only a stop of the engine ends what it was doing.
func rethrowCancellation(_ error: any Error) throws {
    try Task.checkCancellation()
    if error is CancellationError { throw error }
}

/// Listed segments were gone again and again.
struct RemoteChangesTooFast: Error, CustomStringConvertible {
    var description: String {
        "Segments that the bucket listed were gone when they were fetched, again and again "
            + "(segments-gone)"
    }
}

extension DeviceRecord {
    init(_ status: DeviceStatus, seen: Date) {
        self.init(
            device: status.device, name: status.name, program: status.program,
            count: status.count, lastIDs: status.lastIDs.sorted(),
            seen: Int64((seen.timeIntervalSince1970 * 1_000).rounded()),
            retired: status.retired.map { .init(wall: $0.wall, by: $0.by) })
    }
}
