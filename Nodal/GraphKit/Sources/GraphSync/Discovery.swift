import Foundation
import GraphEncryption
import GraphLog
import GraphLogStore
import GraphStore

/// Finds what other devices uploaded, and applies it
/// (docs/storage-sync-next/discovery-and-upload.md, Discovery). One of these
/// lives as long as its engine runs. What it remembers, such as the versions of
/// the objects that it read, isn't stored.
public actor Discovery {
    private let remote: RemoteGraph
    private let store: LogStore
    private let options: Options

    public struct Options: Sendable {
        /// Where large segments are kept while they are read.
        public var cache: URL
        /// How often the status of a retired device is read again once all its
        /// changes are applied.
        public var retiredInterval: Duration = .seconds(24 * 60 * 60)
        /// For how long a device is listed again because its segments
        /// disappear.
        public var listingLimit: Duration = .seconds(30)
        /// Waits before it downloads junk a second time, or lists a device again
        /// and again.
        public var pause: @Sendable () async throws -> Void = {
            try await Task.sleep(for: .seconds(1))
        }

        public init(cache: URL) { self.cache = cache }
    }

    /// What a discovery found besides the changes that it applied.
    public struct Report: Sendable, Equatable {
        /// Changes that are announced, but missing from the bucket.
        public var missing: [DeviceID: ClosedRange<UInt64>] = [:]
        /// Devices whose changes stop at a seq with two different operations.
        public var diverged: [DeviceID: UInt64] = [:]
        /// Devices whose changes, or whose status, this version can't read.
        public var needsUpgrade: Set<DeviceID> = []
        public var directoryNeedsUpgrade = false
        /// Devices of which something couldn't be downloaded, and why. The next
        /// discovery tries again.
        public var failures: [DeviceID: String] = [:]
        /// When the first change that waits for the clock can apply, in
        /// milliseconds since the epoch.
        public var due: Int64?

        public init() {}
    }

    /// The devices whose segments this discovery has compared, each with the
    /// seq of the first operation that differs, or `.max`. Waiting changes of
    /// any other device don't apply, since they may differ from the bucket's.
    private var limits: [DeviceID: UInt64] = [:]

    // What the engine remembers while it runs.
    private var directory: (etag: ETag, devices: Set<DeviceID>)?
    private var statuses: [DeviceID: (etag: ETag, state: StatusState)] = [:]
    private var retiredReads: [DeviceID: ContinuousClock.Instant] = [:]
    /// Segments that are invalid or of an unknown format version. A name holds
    /// one plaintext, so they aren't fetched again.
    private var unusable: [ObjectName: Unusable] = [:]
    /// Overlapping segments, or one alone, that were compared with each other
    /// and with what waits here, and the seq of the first operation that
    /// differs, if one does. What waits changes only as they are received, and
    /// in a rebuild, after which nothing here counts.
    private var compared: [Set<ObjectName>: UInt64?] = [:]
    private var comparedGeneration: UInt64?

    private enum StatusState {
        case head(UInt64, isRetired: Bool)
        case needsUpgrade
        case junk
    }

    private enum Unusable {
        case invalid
        case newerVersion
    }

    public init(remote: RemoteGraph, store: LogStore, options: Options) {
        self.remote = remote
        self.store = store
        self.options = options
    }

    /// Looks for changes once. Call it only when the own-remote check has
    /// succeeded, and while no upload of history is unfinished.
    ///
    /// - Parameter checkOwnStatus: is given this device's own status if it
    ///   isn't the version that `ownStatus` names, before anything is applied, so
    ///   that a copy takes its new identity first. It also records the status.
    ///   If it throws, so does this.
    public func run(
        ownStatus: ETag?,
        checkOwnStatus: (RemoteGraph.RecordReading<DeviceStatus>) async throws -> Void
    ) async throws -> Report {
        var report = Report()
        limits = [:]
        let generation = try await store.tagGeneration()
        if generation != comparedGeneration { compared = [:] }
        comparedGeneration = generation
        let devices = try await readDirectory(&report)
        for device in devices.sorted() where device != (try await store.deviceID()) {
            do {
                try await readStatus(device)
            } catch let error as ObjectStoreError {
                report.failures[device] = error.description
            }
        }
        let own = try await store.deviceID()
        let reading = try await remote.status(of: own, unless: ownStatus)
        if reading != .unchanged { try await checkOwnStatus(reading) }

        // Junk may be damage from transit. It is fetched again only after the
        // other devices' changes, and until then counts as a failed download.
        var again: [DeviceID] = []
        for device in devices.sorted() {
            if try await !receive(device, junkIsFinal: false, &report) { again.append(device) }
        }
        if !again.isEmpty {
            try await options.pause()
            for device in again { _ = try await receive(device, junkIsFinal: true, &report) }
        }
        report.due = try await store.applyWaitingChanges(before: limits)
        try await findMissing(&report)
        return report
    }

    // MARK: The directory and statuses

    private func readDirectory(_ report: inout Report) async throws -> Set<DeviceID> {
        let own = try await store.deviceID()
        let known = Set(try await store.devices().map(\.device)).union([own])
        switch try await remote.directory(unless: directory?.etag) {
        case .unchanged:
            break
        case .found(let version):
            switch version.content {
            case .valid(let content): directory = (version.etag, content.devices)
            case .junk: directory = nil
            case .newerVersion:
                // Go on with the devices that this one knows.
                report.directoryNeedsUpgrade = true
                try await store.addNotice(
                    .upgradeNeeded,
                    "a newer version of the program changed the list of the graph's devices, so "
                        + "new devices aren't seen until this program is updated")
                return known
            }
        case .absent:
            directory = nil
        }
        if let directory, directory.devices.isSuperset(of: known) { return directory.devices }
        // The next discovery reads the version that this writes.
        return try await remote.addToDirectory(known)
    }

    private func readStatus(_ device: DeviceID) async throws {
        if case .head(let head, isRetired: true)? = statuses[device]?.state,
            let last = retiredReads[device], last.duration(to: .now) < options.retiredInterval,
            try await store.appliedSeq(of: device) >= head
        {
            return
        }
        let reading = try await remote.status(of: device, unless: statuses[device]?.etag)
        retiredReads[device] = .now
        switch reading {
        case .unchanged: return
        case .absent: statuses[device] = nil
        case .found(let version):
            switch version.content {
            case .valid(let status):
                try await store.record(DeviceRecord(status, seen: version.lastModified))
                statuses[device] = (
                    version.etag, .head(status.head, isRetired: status.retired != nil))
            case .newerVersion:
                statuses[device] = (version.etag, .needsUpgrade)
                try await store.addNotice(
                    .upgradeNeeded,
                    "the status of device \(device.hex) was written by a newer version, so its "
                        + "changes wait for an update of this program")
            case .junk(let reason):
                statuses[device] = (version.etag, .junk)
                try await store.addNotice(
                    .invalidDeviceStatus,
                    "the status of device \(device.hex) in the remote can't be used, so its new "
                        + "changes aren't applied: \(reason)")
            }
        }
    }

    // MARK: Segments

    /// Downloads and stores the announced changes of a device that this one
    /// lacks, and applies those that follow what it has.
    /// - Returns: false if a segment was junk and `junkIsFinal` isn't set.
    private func receive(
        _ device: DeviceID, junkIsFinal: Bool, _ report: inout Report
    ) async throws -> Bool {
        guard try await device != store.deviceID(), let state = statuses[device]?.state else {
            return true
        }
        guard case .head = state else {
            if case .needsUpgrade = state { report.needsUpgrade.insert(device) }
            return true
        }
        do {
            let start = ContinuousClock.now
            var isFirst = true
            while true {
                switch try await receiveOnce(device, junkIsFinal: junkIsFinal, &report) {
                case .done:
                    limits[device] = report.diverged[device] ?? .max
                    return true
                case .junk: return false
                case .disappeared:
                    // Merged into another segment, by a compactor that may have
                    // read a newer head.
                    guard start.duration(to: .now) < options.listingLimit else {
                        report.failures[device] =
                            "The segments of device \(device.hex) changed again and again while "
                            + "they were downloaded (listing-unstable)"
                        return true
                    }
                    if !isFirst { try await options.pause() }
                    isFirst = false
                    try await readStatus(device)
                }
            }
        } catch let error as ObjectStoreError {
            report.failures[device] = error.description
            return true
        }
    }

    private enum Outcome { case done, junk, disappeared }

    private func receiveOnce(
        _ device: DeviceID, junkIsFinal: Bool, _ report: inout Report
    ) async throws -> Outcome {
        guard case .head(let head, _)? = statuses[device]?.state else { return .done }
        let applied = try await store.appliedSeq(of: device)
        guard head > applied else { return .done }
        let listing = try await remote.segments(of: device, above: applied)
        for name in listing.otherNames {
            try await store.addNotice(
                .invalidSegment, "the object \(name) in the remote isn't a segment")
        }
        for group in Self.overlapping(listing.segments.filter { $0.seqs.upperBound <= head }) {
            let usable = group.filter { unusable[$0.name] == nil }
            if group.contains(where: { unusable[$0.name] == .newerVersion }) {
                report.needsUpgrade.insert(device)
            }
            let names = Set(usable.map(\.name))
            if case .some(.some(let seq)) = compared[names] {
                report.diverged[device] = seq
                return .done
            }
            // They are fetched once even if all their operations wait here
            // already, since those may differ.
            if usable.isEmpty { continue }
            if compared[names] != nil {
                var holdsAll = true
                for segment in usable where holdsAll {
                    holdsAll = try await store.holds(segment.seqs, of: device)
                }
                if holdsAll { continue }
            } else if try await store.appliedSeq(of: device) >= names.map(\.lastSeq).max()! {
                continue
            }
            var opened: [(segment: RemoteSegment, content: SegmentContent)] = []
            for segment in usable {
                switch try await remote.fetch(segment, cache: options.cache) {
                case .absent: return .disappeared
                case .junk(let junk):
                    guard junkIsFinal else { return .junk }
                    try await reject(segment, junk.description)
                case .opened(let content):
                    switch try LogSegment.read(
                        content.source(), graph: remote.graph, device: device, seqs: segment.seqs)
                    {
                    case .valid: opened.append((segment, content))
                    case .invalid(let reason): try await reject(segment, reason)
                    case .newerVersion:
                        unusable[segment.name] = .newerVersion
                        report.needsUpgrade.insert(device)
                        try await store.addNotice(
                            .upgradeNeeded,
                            "changes of device \(device.hex) were uploaded in a newer format and "
                                + "wait for an update of this program")
                    }
                }
            }
            let from = try await store.appliedSeq(of: device)
            let conflict = try Self.conflict(
                in: opened, graph: remote.graph, above: from)
            var limit = conflict?.seq ?? .max
            var differing: RemoteSegment?
            for (segment, content) in opened {
                if let seq = try await store.firstDifference(
                    from: content.source(), of: device, seqs: segment.seqs), seq < limit
                {
                    (limit, differing) = (seq, segment)
                }
            }
            for (segment, content) in opened {
                _ = try await store.receive(
                    segment: content.source(), of: device, seqs: segment.seqs, before: limit)
            }
            compared[Set(opened.map(\.segment.name))] = .some(limit == .max ? nil : limit)
            if let differing {
                report.diverged[device] = limit
                try await store.addNotice(
                    .copyDiverged,
                    "change \(limit) of device \(device.hex) waits here and differs from the one in "
                        + "the remote, in \(differing.name.path), so none of its changes from there "
                        + "on are applied; ge sync rebuild --from-remote takes the remote's")
                return .done
            }
            if let conflict {
                report.diverged[device] = conflict.seq
                try await store.addNotice(
                    .copyDiverged,
                    "the remote holds two different changes \(conflict.seq) of device "
                        + "\(device.hex), so none of its changes from there on are applied; they "
                        + "are in \(conflict.names.map(\.path).sorted().joined(separator: " and "))")
                return .done
            }
        }
        return .done
    }

    private func reject(_ segment: RemoteSegment, _ reason: String) async throws {
        unusable[segment.name] = .invalid
        try await store.addNotice(
            .invalidSegment, "the segment \(segment.name.path) can't be used: \(reason)")
    }

    /// Groups the segments so that those of different groups share no seq, in
    /// the order of their seqs.
    static func overlapping(_ segments: [RemoteSegment]) -> [[RemoteSegment]] {
        var groups: [[RemoteSegment]] = []
        var end: UInt64 = 0
        for segment in segments.sorted(by: { $0.seqs.lowerBound < $1.seqs.lowerBound }) {
            if groups.isEmpty || segment.seqs.lowerBound > end {
                groups.append([segment])
            } else {
                groups[groups.count - 1].append(segment)
            }
            end = max(end, segment.seqs.upperBound)
        }
        return groups
    }

    /// The first seq above `applied` at which two of the segments hold different
    /// operations.
    private static func conflict(
        in segments: [(segment: RemoteSegment, content: SegmentContent)], graph: GraphID,
        above applied: UInt64
    ) throws -> (seq: UInt64, names: [ObjectName])? {
        guard segments.count > 1 else { return nil }
        var seen: [UInt64: (hash: ContentHash, name: ObjectName)] = [:]
        var first: (seq: UInt64, names: [ObjectName])?
        for (segment, content) in segments {
            _ = try LogSegment.read(
                content.source(), graph: graph, device: segment.device, seqs: segment.seqs
            ) { verdict, bytes in
                guard let seq = verdict.id?.seq, seq > applied else { return }
                let hash = try ContentHash(of: bytes)
                guard let other = seen[seq] else {
                    seen[seq] = (hash, segment.name)
                    return
                }
                if other.hash != hash, seq < first?.seq ?? .max {
                    first = (seq, [other.name, segment.name])
                }
            }
        }
        return first
    }

    /// Changes that are announced and that no segment gave.
    private func findMissing(_ report: inout Report) async throws {
        for (device, status) in statuses {
            guard case .head(let head, _) = status.state, report.failures[device] == nil,
                report.diverged[device] == nil, !report.needsUpgrade.contains(device)
            else { continue }
            let applied = try await store.appliedSeq(of: device)
            guard applied < head, let end = try await store.gap(after: applied, of: device) else {
                continue
            }
            report.missing[device] = (applied + 1)...min(end, head)
        }
    }
}

extension ObjectName {
    /// The last seq of a segment, 0 for anything else.
    fileprivate var lastSeq: UInt64 {
        if case .segment(_, let seqs, _) = self { seqs.upperBound } else { 0 }
    }
}

extension ContentHash {
    /// Reads the bytes in pieces.
    fileprivate init(of source: ByteSource) throws {
        var hasher = ContentHasher()
        for start in stride(from: 0, to: source.count, by: 1_024 * 1_024) {
            hasher.update(try source.read(start..<min(start + 1_024 * 1_024, source.count)))
        }
        self = hasher.hash
    }
}

extension DeviceRecord {
    init(_ status: DeviceStatus, seen: Date) {
        self.init(
            device: status.device, name: status.name, program: status.program,
            head: status.head, vector: status.encodedVector,
            seen: Int64((seen.timeIntervalSince1970 * 1_000).rounded()),
            retired: status.retired.map { .init(wall: $0.wall, by: $0.by) })
    }
}
