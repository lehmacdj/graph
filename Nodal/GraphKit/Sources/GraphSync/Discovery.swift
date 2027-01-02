import Foundation
import GraphEncryption
import GraphLog
import GraphLogStore
import GraphStore

/// Finds what is new in the bucket, and brings it into the database
/// (docs/storage-sync/discovery-and-upload.md, Discovery). One of these
/// lives as long as its engine runs. What it remembers, such as the versions of
/// the objects that it read, isn't stored.
///
/// Only for a key that is known to be the graph's (see `KeyFinder`). It throws
/// `WrongGraphKey` before it reads anything else if the directory has another.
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
        /// Why some changes of this device may stay unsent.
        var marksError: LogStoreError?

        fileprivate mutating func fail(_ object: String, _ error: any Error) {
            failureCount += 1
            if failures.count < 5 { failures[object] = describe(error) }
        }
    }

    private struct Directory {
        var etag: ETag
        /// Nil if it is of a version that this program doesn't know.
        var devices: Set<DeviceID>?
    }

    private var directory: Directory?
    private var statuses: [DeviceID: (etag: ETag, needsUpgrade: Bool, isJunk: Bool)] = [:]
    /// Counts listings and rounds of fetching.
    private var counter: Int64 = 0
    /// When all logs were listed for a complete listing that isn't finished.
    private var listedAll: ContinuousClock.Instant?
    /// How many pages of all logs the listings since the last whole one have shown. Only more is
    /// progress, so that a listing that always fails at one page doesn't keep a program waiting.
    private var pagesOfFailed = 0
    /// The same for the logs of single devices, which are listed in each look until all in them is read.
    private var pagesOfUnread = 0
    /// The same for the parts of large segments that aren't stored yet.
    private var partsOfUnread: [RemoteSegment: Int] = [:]
    /// Whether segments that a listing had shown were gone in a later one.
    private var hasLostSegments = false
    /// Why the last `mendUnsentMarks` failed. The next is a day later, and the user is told until then.
    private var marksError: LogStoreError?
    /// Whether that showed a format that this program doesn't know, and whether
    /// that is one of changes.
    private var newerFormat = (any: false, changes: false)
    /// Whether the last discovery found this device's status missing or junk.
    private(set) var hasLostOwnStatus = false
    /// Whether the list of devices is of a version that this program doesn't know.
    private(set) var newerDirectory: NewerRemoteFormat?
    /// Names in the bucket that nothing should have, as they were reported.
    private var reportedNames: Set<String> = []

    init(remote: RemoteGraph, store: LogStore, options: EngineOptions) {
        self.remote = remote
        self.store = store
        self.options = options
    }

    /// Reads the directory, the statuses, and what they announce. Once a day it
    /// also lists and reads everything.
    /// - Parameter isRepair: whether to do the first stage of a repair: it lists
    ///   and reads everything now, and marks what the bucket lacks.
    func run(isRepair: Bool = false) async throws -> Report {
        try await store.prepareListings()
        var report = Report()
        let state = try await store.syncState()
        let isListingDue = state.isListingDue || isRepair
        // A new device isn't listed before it has read the history.
        var devices = try await readDirectory(state, &report)
        devices.insert(state.device)
        var mustList = isRepair || isListingDue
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
        // A good one counts as junk too after two damaged downloads.
        if mustList { statuses = statuses.filter { !$0.value.isJunk } }
        try await readStatuses(devices, all: isListingDue, &report)
        if report.needsUpgrade { try await store.addNewerFormat() }
        if try await store.syncState().isRetired { return report }
        if mustList {
            do {
                try await store.mendUnsentMarks()
                marksError = nil
            } catch let error as LogStoreError {
                marksError = error
            }
            do {
                try await store.retryInvalidSegments()
                try await listAll()
                hasLostSegments = false
            } catch {
                try note(error, of: "the listing of all logs", in: &report)
            }
        }
        report.marksError = marksError
        try await readLogs(&report)
        if isListingDue {
            report.isListingUnfinished = true
            // Otherwise a repair could take for sent what the index lacks.
            let mayFinish = !isRepair || marksError == nil
            if listedAll != nil, mayFinish {
                try await finishListing(isFresh: isFresh, isRepair: isRepair, &report)
            }
        }
        return report
    }

    /// One object that fails doesn't stop the others, but a stop does, and a
    /// directory with another key.
    private func note(_ error: any Error, of object: String, in report: inout Report) throws {
        try rethrowCancellation(error)
        if error is WrongGraphKey { throw error }
        report.fail(object, error)
    }

    // MARK: Devices

    /// - Returns: the devices whose statuses are to be read.
    private func readDirectory(
        _ state: SyncState, _ report: inout Report
    ) async throws -> Set<DeviceID> {
        var known = Set(try await store.devices().map(\.device))
        // A request to retire it that failed leaves a row.
        if state.maintenance == .joining { known.remove(state.device) }
        if state.mayUpload { known.insert(state.device) }
        switch try await remote.directory(unless: directory?.etag) {
        case .unchanged: break
        case .absent: (directory, newerDirectory) = (nil, nil)
        case .found(let version):
            newerDirectory = nil
            switch version.content {
            case .valid(let content):
                directory = Directory(etag: version.etag, devices: content.devices)
            case .newerVersion(let number):
                directory = Directory(etag: version.etag)
                newerDirectory = .directory(number)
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
        hasLostOwnStatus = false
        let own = try await store.deviceID()
        let retiring = try await store.syncState().retiring
        let finished = all ? [] : try await store.finishedDevices()
        for device in devices.subtracting(finished).sorted() {
            do {
                let isUsable = try await readStatus(device)
                if device == own, !isUsable { hasLostOwnStatus = true }
                // It says how the write has ended, also if it hasn't changed.
                if device == retiring { try await store.forgetRetiring() }
            } catch {
                try note(error, of: ObjectName.status(device).path, in: &report)
            }
            if statuses[device]?.needsUpgrade == true { report.needsUpgrade = true }
        }
    }

    /// - Returns: false if it is missing, or found to be junk.
    private func readStatus(_ device: DeviceID) async throws -> Bool {
        switch try await remote.status(of: device, unless: statuses[device]?.etag) {
        case .unchanged: break
        case .absent:
            statuses[device] = nil
            return false
        case .found(let version):
            switch version.content {
            case .valid(let status):
                try await store.record(DeviceRecord(status, seen: version.lastModified))
                try await dropNotice(ofStatus: device)
                statuses[device] = (version.etag, needsUpgrade: false, isJunk: false)
            case .newerVersion:
                try await dropNotice(ofStatus: device)
                statuses[device] = (version.etag, needsUpgrade: true, isJunk: false)
                try await store.addNotice(
                    .upgradeNeeded,
                    "the status of device \(device.hex) was written by a newer version, so its "
                        + "changes wait for an update of this program (upgrade-needed)")
            case .junk(let reason):
                statuses[device] = (version.etag, needsUpgrade: false, isJunk: true)
                try await store.addNotice(
                    .invalidDeviceStatus,
                    Self.status(of: device) + " in the bucket can't be used, so its new changes "
                        + "aren't seen at once: \(reason) (invalid-device-status)",
                    replacing: Self.status(of: device))
                return false
            }
        }
        return true
    }

    /// How the notice about a status begins.
    private static func status(of device: DeviceID) -> String { "the status of device \(device.hex)" }

    /// It opens again.
    private func dropNotice(ofStatus device: DeviceID) async throws {
        try await store.dropNotices(.invalidDeviceStatus, about: Self.status(of: device))
    }

    // MARK: Logs

    /// Lists the logs that have announced something new, and reads everything
    /// that waits.
    private func readLogs(_ report: inout Report) async throws {
        var listed: [LogStore.UnreadLog] = []
        var pages = 0
        for log in try await store.unreadLogs() {
            do {
                try await list(log.device, above: log.readTo) {
                    pages += 1
                    if pages > pagesOfUnread {
                        pagesOfUnread = pages
                        remote.onProgress()
                    }
                }
                listed.append(log)
            } catch {
                try note(error, of: "the listing of ops/v1/\(log.device.hex)/", in: &report)
            }
        }
        try await fetchAll(&report)
        try await store.finishReading(listed)
        if report.failures.isEmpty { pagesOfUnread = 0 }
    }

    private func list(
        _ device: DeviceID, above position: UInt64, onPage: () -> Void = {}
    ) async throws {
        counter += 1
        let listing = counter
        var otherNames: [String] = []
        try await remote.forEachSegmentPage(of: device, above: position) { segments, others in
            try await store.add(segments, listing: listing)
            otherNames += unreported(others)
            onPage()
        }
        if try await store.finishListing(listing, of: device, above: position) {
            hasLostSegments = true
        }
        try await store.recordJoiningTotal()
        try await report(otherNames, .invalidSegment)
    }

    /// Reads what is new in this device's whole log, where a copy of its database
    /// may have written. Then a status can replace one that was lost. Throws if a
    /// segment can't be fetched, since the status must not pass it.
    /// - Returns: the position after which the new status goes on: the last one that
    ///   was read, or that of the last status that was seen, if it is higher. A
    ///   name alone doesn't count, since anybody with a credential can plant one.
    func readOwnLog() async throws -> UInt64 {
        try await store.prepareListings()
        let own = try await store.deviceID()
        let known = try await store.devices().first { $0.device == own }?.count ?? 0
        try await list(own, above: 0)
        var report = Report()
        try await fetchAll(of: own, &report)
        if try await store.isWaiting(for: own) {
            throw OwnLogUnread(reason: report.failures.min { $0.key < $1.key }.map {
                "\($0.key): \($0.value)"
            })
        }
        let last = max(known, try await store.lastListedAsRead(of: own))
        try await store.finishReading([])
        try await store.recordReading(of: own, to: last)
        return last
    }

    /// Of names that nothing should have, those to report now. The next listing
    /// goes on with others.
    private func unreported(_ names: [String]) -> [String] {
        guard reportedNames.count < 1_000 else { return [] }
        return Array(names.filter { !reportedNames.contains($0) }.prefix(5))
    }

    /// Reports each once.
    private func report(_ names: [String], _ kind: NoticeKind) async throws {
        for name in unreported(names) {
            reportedNames.insert(name)
            try await store.addNotice(
                kind,
                "the object \(remote.root)\(name)\(Self.hasUnknownName) of this graph has, and was "
                    + "skipped (unknown-object-name)")
        }
    }

    // MARK: Fetching

    /// The most memory that the segments in flight take together. One is always
    /// fetched, whatever it takes.
    static let memoryLimit: Int64 = 32 * 1_024 * 1_024
    /// After so many failures in a row, the bucket can't be reached, or the database not
    /// written.
    static let failuresInARow = 20
    /// How long a log is listed again whose listed segments are gone.
    static let relistingTime = Duration.seconds(30)

    /// Fetches everything that waits. A segment that is gone was merged into
    /// another one, so its log is listed again.
    /// - Parameter device: only what is in its log.
    private func fetchAll(of device: DeviceID? = nil, _ report: inout Report) async throws {
        let start = options.now()
        for attempt in 0..<30 {
            let gone = try await fetch(of: device, &report)
            if gone.isEmpty { return }
            if attempt > 0 {
                guard options.now() - start < Self.relistingTime else { break }
                try await options.sleep(.seconds(1))
            }
            for (device, last) in gone {
                do {
                    // What holds the changes now ends there or later.
                    try await list(device, above: last - 1)
                } catch {
                    try note(error, of: "the listing of ops/v1/\(device.hex)/", in: &report)
                }
            }
        }
        report.fail("ops/v1/", RemoteChangesTooFast())
    }

    /// Segments are stored together, so many at most, since each transaction writes much more
    /// than a small segment holds.
    static let segmentsInATransaction = 512

    /// Fetches each segment that waits once, several at a time, and stores them
    /// as they come. While others keep coming, they wait for each other for a second at most.
    /// - Returns: the logs in which some are gone, each with the lowest position
    ///   at which one of them ends.
    private func fetch(
        of device: DeviceID?, _ report: inout Report
    ) async throws -> [DeviceID: UInt64] {
        counter += 1
        let round = counter
        var gone: [DeviceID: UInt64] = [:]
        var (failuresInARow, storeFailures) = (0, 0)
        try await withThrowingTaskGroup(
            // Nil when a second is over.
            of: (RemoteSegment, Result<RemoteGraph.SegmentReading, any Error>)?.self
        ) { group in
            // One that has to wait until there is room for it.
            var next: RemoteSegment?
            // Those that are to be stored take memory too.
            var (inFlight, memory) = (0, Int64(0))
            var opened: [(segment: RemoteSegment, content: SegmentContent)] = []
            // How many are stored together: more each time, and again one alone after a failure.
            var most = 1
            // For how long they wait for each other.
            var (isTimed, isTimeOver) = (false, false)
            while true {
                if !opened.isEmpty,
                    inFlight == 0 || inFlight < options.fetchesInFlight - 1
                        || opened.count >= most || isTimeOver
                {
                    let some = opened
                    opened = []
                    memory -= some.reduce(0) { $0 + Self.memory(for: $1.segment) }
                    try await store(some, &storeFailures, &report)
                    most = storeFailures == 0 ? min(2 * most, Self.segmentsInATransaction) : 1
                }
                isTimeOver = false
                while inFlight < options.fetchesInFlight,
                    max(failuresInARow, storeFailures) < Self.failuresInARow
                {
                    if next == nil { next = try await store.nextListed(round: round, of: device) }
                    guard let segment = next,
                        memory == 0 || memory + Self.memory(for: segment) <= Self.memoryLimit
                    else { break }
                    next = nil
                    inFlight += 1
                    memory += Self.memory(for: segment)
                    group.addTask { [remote, options] in
                        do {
                            return (
                                segment,
                                .success(
                                    try await remote.fetch(segment, cache: options.cache) {
                                        await self.hasArrived($0, of: segment)
                                    }))
                        } catch {
                            return (segment, .failure(error))
                        }
                    }
                }
                if inFlight == 0 && opened.isEmpty { return group.cancelAll() }
                if !opened.isEmpty && !isTimed {
                    isTimed = true
                    group.addTask { [options] in
                        try? await options.sleep(.seconds(1))
                        return nil
                    }
                }
                guard let (segment, reading) = try await group.next()! else {
                    (isTimed, isTimeOver) = (false, true)
                    continue
                }
                inFlight -= 1
                do {
                    switch try reading.get() {
                    case .opened(let content):
                        opened.append((segment, content))
                        failuresInARow = 0
                        continue
                    case .absent:
                        let last = segment.positions.upperBound
                        gone[segment.device] = min(gone[segment.device] ?? last, last)
                    case .junk(let junk): throw junk
                    case .tooLarge:
                        try await store.setListed(segment, .invalid)
                        try await reportInvalid(
                            segment,
                            "it is larger than a segment can be (\(segment.size) bytes)")
                        failuresInARow = 0
                    }
                } catch {
                    // A stop keeps as many of those that are here as fit into a transaction.
                    if Task.isCancelled { try? await store(opened) }
                    if try await !isInvalid(segment, after: error) {
                        report.fail(segment.name.path, error)
                        failuresInARow += 1
                    }
                }
                memory -= Self.memory(for: segment)
            }
        }
        return gone
    }

    private func hasArrived(_ parts: Int, of segment: RemoteSegment) {
        if parts <= partsOfUnread[segment] ?? 0 { return }
        partsOfUnread[segment] = parts
        remote.onProgress()
    }

    /// Whether a segment that failed was junk for the second time. Otherwise it is tried again.
    private func isInvalid(
        _ segment: RemoteSegment, after error: any Error
    ) async throws -> Bool {
        try rethrowCancellation(error)
        guard try await store.noteFailure(of: segment, isJunk: error is JunkObject) else {
            return false
        }
        try await reportInvalid(segment, (error as? JunkObject)?.reason ?? describe(error))
        return true
    }

    /// Its envelope and its plaintext, or as much of them as is in memory at a
    /// time.
    private static func memory(for segment: RemoteSegment) -> Int64 {
        2 * min(max(segment.size, 0), RemoteGraph.partSize)
    }

    /// Stores what was fetched, each alone if that fails, so that one that can't be stored
    /// doesn't hold up the others. After too many failures in a row, the rest is fetched again
    /// by the next discovery.
    private func store(
        _ opened: [(segment: RemoteSegment, content: SegmentContent)],
        _ failuresInARow: inout Int, _ report: inout Report
    ) async throws {
        guard failuresInARow < Self.failuresInARow else { return }
        if opened.count > 1 {
            do {
                return try await store(opened)
            } catch {
                try rethrowCancellation(error)
                // Each may have taken 5 seconds, if another program holds the database.
                failuresInARow += 1
            }
        }
        for one in opened where failuresInARow < Self.failuresInARow {
            do {
                try await store([one])
                failuresInARow = 0
            } catch {
                if try await isInvalid(one.segment, after: error) { continue }
                report.fail(one.segment.name.path, error)
                failuresInARow += 1
            }
        }
    }

    /// Stores what was fetched. If it throws, all of it is to be stored or fetched again.
    private func store(
        _ opened: [(segment: RemoteSegment, content: SegmentContent)]
    ) async throws {
        let verdicts = try await store.receive(opened.map { segment, content in
            LogStore.OpenedSegment(
                content.source(), of: segment.device, positions: segment.positions,
                tag: segment.tag)
        })
        for ((segment, _), verdict) in zip(opened, verdicts) {
            switch verdict {
            case .valid:
                try await store.setListed(segment, .read)
                partsOfUnread[segment] = nil
                try await store.dropNotices(.invalidSegment, about: remote.key(segment.name))
            case .newerVersion:
                try await store.setListed(segment, .newer)
                try await store.addUnusable(segment, isNewer: true)
                try await store.addNotice(
                    .upgradeNeeded,
                    "changes in the bucket were written by a newer version, and wait for an update "
                        + "of this program. Until then, it can't tell whether something is missing "
                        + "(upgrade-needed)",
                    replacing: "were written by a newer version, and wait for an update")
            case .invalid(let reason):
                try await store.setListed(segment, .invalid)
                try await reportInvalid(segment, reason)
            }
        }
    }

    private func reportInvalid(_ segment: RemoteSegment, _ reason: String) async throws {
        try await store.addUnusable(segment, isNewer: false)
        try await store.addNotice(
            .invalidSegment,
            "the object \(remote.key(segment.name))\(Self.isInvalid): \(reason). If other "
                + "devices report it too, delete it in the bucket, then run ge sync repair on every "
                + "device. If only this one does, its downloads were probably damaged, and nothing "
                + "should be deleted (invalid-segment)")
    }

    private static let isInvalid = " can't be used"
    private static let hasUnknownName = " in the bucket has a name that nothing"

    /// The keys that notices about segments name.
    private func reportedKeys() async throws -> Set<String> {
        let start = "\(NoticeKind.invalidSegment.rawValue): the object "
        return Set(try await store.notices().filter { $0.hasPrefix(start) }.compactMap { notice in
            let rest = notice.dropFirst(start.count)
            let end = [Self.isInvalid, Self.hasUnknownName]
                .compactMap { rest.range(of: $0)?.lowerBound }.min()
            return end.map { String(rest[..<$0]) }
        })
    }

    // MARK: The complete listing

    /// Lists the statuses, and the formats that the bucket holds.
    /// - Returns: the devices that have a status.
    private func listDevicesAndFormats() async throws -> Set<DeviceID> {
        newerFormat = (false, false)
        let folders = try await remote.store.listAll(prefix: remote.root, delimiter: "/")
            .commonPrefixes.map { String($0.dropFirst(remote.root.count)) }
        // What a later program puts under the last two is in the log too.
        if !Set(folders).isSubset(of: ["ops/", "blobs/", "devices/", "snapshots/", "merged/"]) {
            newerFormat.any = true
        }
        for folder in ["ops/", "blobs/", "devices/"] {
            let prefix = remote.root + folder
            for version in try await remote.store.listAll(prefix: prefix, delimiter: "/")
                .commonPrefixes
            {
                let name = version.dropFirst(prefix.count).dropLast()
                if name.first == "v", let number = Int(name.dropFirst()), number > 1 {
                    newerFormat.any = true
                    if folder == "ops/" { newerFormat.changes = true }
                }
            }
        }
        if newerFormat.any {
            try await store.addNotice(
                .upgradeNeeded,
                "the bucket holds data of a newer version of the program. "
                    + (newerFormat.changes
                        ? "Until this one is updated, it can't tell whether something is missing"
                        : "Update this one to use it")
                    + " (upgrade-needed)",
                replacing: "holds data of a newer version of the program")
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
        var pages = 0
        var otherNames: [String] = []
        var gone = try await reportedKeys()
        try await remote.forEachSegmentPage(of: nil) { segments, others in
            try await store.add(segments, listing: listing)
            if !gone.isEmpty {
                gone.subtract(segments.map { remote.key($0.name) })
                gone.subtract(others.map { remote.root + $0 })
            }
            otherNames += unreported(others)
            pages += 1
            if pages > pagesOfFailed {
                pagesOfFailed = pages
                remote.onProgress()
            }
        }
        pagesOfFailed = 0
        if try await store.finishListing(listing) { hasLostSegments = true }
        try await store.recordJoiningTotal()
        listedAll = options.now()
        for key in gone { try await store.dropNotices(.invalidSegment, about: "\(key) ") }
        try await report(otherNames, .invalidSegment)
    }

    /// Compares the bucket with the log once everything in it has been read.
    /// Lists once more before it says that something is missing, so that an
    /// upload in progress doesn't count.
    /// - Parameter isFresh: whether everything was listed in this discovery.
    ///   Otherwise the listing doesn't know what was uploaded since.
    /// - Parameter isRepair: whether to mark what the bucket lacks as not sent.
    private func finishListing(
        isFresh: Bool, isRepair: Bool, _ report: inout Report
    ) async throws {
        do {
            if isRepair {
                // It has listed twice then, and `BucketRepair` looks for the files.
                guard try await listUntilNothingIsLost(&report) else { return }
                let isAllKnown = try await isAllKnown()
                guard try await store.markWhatTheBucketLacks(
                    isAllKnown: isAllKnown,
                    needsUpgrade: !isAllKnown || newerFormat.any || report.needsUpgrade)
                else { return }
            } else {
                if try await store.hasListed(.waiting) { return }
                if !isFresh, try await !listAgain(&report) { return }
                var missing = try await missingChanges()
                if missing?.isEmpty == false {
                    guard try await listAgain(&report) else { return }
                    missing = try await missingChanges()
                }
                let lacking = try await store.missingFiles()
                var found: Set<ContentHash> = []
                for blob in lacking where try await remote.has(blob) { found.insert(blob) }
                try await store.removeMissingFiles(found)
                try await store.recordListing(
                    missing: missing,
                    needsUpgrade: missing == nil || newerFormat.any || report.needsUpgrade)
            }
            listedAll = nil
            report.isListingUnfinished = false
        } catch {
            try note(error, of: "the complete listing", in: &report)
        }
    }

    /// Whether no newer program wrote segments, which could hold any change.
    private func isAllKnown() async throws -> Bool {
        let hasNewerSegments = try await store.hasListed(.newer)
        return !newerFormat.changes && !hasNewerSegments
    }

    /// Nil if that can't be told.
    private func missingChanges() async throws -> MissingChanges? {
        try await isAllKnown() ? try await store.missingChanges() : nil
    }

    /// Lists and reads until a listing still has every segment of the one before.
    /// Others may upload meanwhile. An object that was junk is also fetched a
    /// second time by this.
    /// - Returns: whether everything that they showed has been read.
    private func listUntilNothingIsLost(_ report: inout Report) async throws -> Bool {
        var isRead = try await listAgain(&report)
        while hasLostSegments {
            hasLostSegments = false
            isRead = try await listAgain(&report)
        }
        // Then what failed at first succeeded later.
        if isRead { report.failures = report.failures.filter { !$0.key.hasPrefix("ops/v1/") } }
        return isRead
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

/// This device's status was lost, and a new one has to wait.
struct OwnLogUnread: Error, CustomStringConvertible {
    /// The first object that couldn't be fetched, and why.
    var reason: String?

    var description: String {
        "This device's status in the bucket is lost, and a new one can't be written before all of "
            + "the device's own log there can be read"
            + (reason.map { ": \($0)" } ?? "") + " (own-log-unread)"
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
