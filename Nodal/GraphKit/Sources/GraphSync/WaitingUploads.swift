import Foundation
import GraphEncryption
import GraphLog
import GraphLogStore
import GraphStore

/// What the uploader remembers while it runs about the changes that wait under
/// earlier ids.
struct WaitingUploads {
    /// Segments that hold no other change than the ones that wait here.
    var compared: Set<ObjectName> = []
    /// Segments that can't be used, with whether an update may change that.
    var unusable: [ObjectName: Bool] = [:]
    /// The segments listed, and the head, when the changes of an id turned out
    /// to wait behind a gap. Nothing is tried again before those change.
    var behindGap: [DeviceID: (segments: Set<ObjectName>, head: UInt64)] = [:]
}

/// Sends the changes that this device made under an earlier id and hadn't
/// announced (docs/storage-sync-next/copies-and-device-identity.md, Changes
/// that wait under an earlier id).
extension Uploader {
    /// Why changes go on waiting under an earlier id.
    public enum Waiting: Sendable, Equatable {
        /// The bucket holds a different change with this seq, so the changes
        /// from there on need new numbers. Nothing may be downloaded or
        /// uploaded before that: a removal could name the wrong edit.
        case differs(UInt64)
        /// The bucket lacks these earlier changes, and so does this device.
        /// [OPEN: giving-up-on-lost-changes]
        case behindGap([ClosedRange<UInt64>])
        /// A newer program wrote the status or a segment of the id.
        case needsUpgrade
        /// A notice says why.
        case blocked
    }

    /// Compares the changes that wait with the bucket's, and sends them. Runs
    /// before the first upload under a new id, and before every discovery while
    /// changes wait.
    /// - Returns: the ids under which changes still wait.
    public func sendWaitingChanges() async throws -> [DeviceID: Waiting] {
        var result: [DeviceID: Waiting] = [:]
        for device in try await store.waitingIDs().keys.sorted() {
            let subject = "the edits that this device made as \(device.hex) aren't syncing"
            do {
                result[device] = try await sendWaitingChanges(of: device)
                if result[device] != .blocked {
                    try await store.dropNotices(.uploadBlocked, starting: subject)
                }
            } catch let blocked as UploadBlocked {
                try await store.addNotice(.uploadBlocked, "\(subject), because \(blocked.reason)")
                result[device] = .blocked
            }
        }
        return result
    }

    private func sendWaitingChanges(of device: DeviceID) async throws -> Waiting? {
        guard let changes = try await store.waitingChanges(of: device) else { return nil }
        var hasUploaded = false
        while true {
            let reading = try await remote.status(of: device)
            var head: UInt64 = 0
            var isMissing = true
            if case .found(let version) = reading {
                switch version.content {
                case .valid(let status): (head, isMissing) = (status.head, false)
                case .newerVersion: return .needsUpgrade
                case .junk: break
                }
            }
            let segments: [RemoteSegment]
            switch try await compare(changes, of: device) {
            case .differs(let seq): return .differs(seq)
            case .needsUpgrade: return .needsUpgrade
            case .same(let valid): segments = valid
            }
            let names = Set(segments.map(\.name))
            if !isMissing, let last = waiting.behindGap[device], last == (names, head) {
                return .behindGap(try await gaps(changes, of: device, segments, head))
            }
            // Readers skip a segment that ends above the head.
            let limit = max(changes.upperBound, head)
            let missing = OwnRemoteCheck.uncovered(
                1...changes.upperBound,
                by: segments.map(\.seqs).filter { $0.upperBound <= limit })
            if !hasUploaded {
                try await upload(try await store.blobs(namedBy: changes, of: device))
                for range in missing {
                    for held in try await store.heldSeqs(range, of: device) {
                        try await upload(held, of: device, isHistory: true)
                    }
                }
                // Another copy may have uploaded meanwhile, so compare again.
                hasUploaded = true
                continue
            }
            if !missing.isEmpty {
                waiting.behindGap[device] = (names, head)
                let gaps = try await gaps(changes, of: device, segments, head)
                try await store.addNotice(
                    .changesLost,
                    "the remote lacks changes \(Self.list(gaps)) of device \(device.hex), an "
                        + "earlier id of this device, so its edits after those wait here; "
                        + "ge sync restore on a device or from an export that holds them "
                        + "brings them back")
                return .behindGap(gaps)
            }
            waiting.behindGap[device] = nil
            if head < changes.upperBound {
                guard try await raise(device, to: changes.upperBound, reading) else { continue }
            }
            try await store.recordSent(changes.upperBound, of: device)
            return nil
        }
    }

    private func gaps(
        _ changes: ClosedRange<UInt64>, of device: DeviceID, _ segments: [RemoteSegment],
        _ head: UInt64
    ) async throws -> [ClosedRange<UInt64>] {
        let limit = max(changes.upperBound, head)
        let held = try await store.heldSeqs(1...changes.upperBound, of: device)
        return OwnRemoteCheck.uncovered(
            1...changes.upperBound,
            by: held + segments.map(\.seqs).filter { $0.upperBound <= limit })
    }

    private static func list(_ ranges: [ClosedRange<UInt64>]) -> String {
        ranges.map {
            $0.count == 1 ? "\($0.lowerBound)" : "\($0.lowerBound) to \($0.upperBound)"
        }.joined(separator: ", ")
    }

    private enum Comparison {
        case same([RemoteSegment])
        case differs(UInt64)
        case needsUpgrade
    }

    /// Compares the waiting changes with every segment that holds their seqs.
    /// Names say enough about the others.
    private func compare(
        _ changes: ClosedRange<UInt64>, of device: DeviceID
    ) async throws -> Comparison {
        let start = ContinuousClock.now
        listing: while true {
            var valid: [RemoteSegment] = []
            var difference: (seq: UInt64, segment: RemoteSegment)?
            var needsUpgrade = false
            for segment in try await remote.segments(of: device, above: 0).segments {
                if let isNewer = waiting.unusable[segment.name] {
                    needsUpgrade = needsUpgrade || isNewer
                    continue
                }
                if !segment.seqs.overlaps(changes) || waiting.compared.contains(segment.name) {
                    valid.append(segment)
                    continue
                }
                switch try await remote.openChecked(segment, cache: options.cache) {
                case .absent:
                    guard start.duration(to: .now) < .seconds(30) else {
                        throw ObjectStoreError.invalidResponse(
                            "The segments of device \(device.hex) changed again and again while "
                                + "they were downloaded (listing-unstable)")
                    }
                    try await remote.retries.pause(1)
                    continue listing
                case .junk(let reason):
                    waiting.unusable[segment.name] = false
                    try await store.addNotice(
                        .invalidSegment,
                        "the segment \(segment.name.path) can't be used: \(reason)")
                case .newerVersion:
                    waiting.unusable[segment.name] = true
                    needsUpgrade = true
                case .valid(let content):
                    let seq = try await store.firstDifference(
                        from: content.source(), of: device, seqs: segment.seqs)
                    if let seq, changes.contains(seq) {
                        if seq < difference?.seq ?? .max { difference = (seq, segment) }
                    } else {
                        waiting.compared.insert(segment.name)
                        valid.append(segment)
                    }
                }
            }
            if let difference {
                try await store.addNotice(
                    .copyDiverged,
                    "this device made change \(difference.seq) as \(device.hex) before it took a "
                        + "new id, and the remote holds another one, in "
                        + "\(difference.segment.name.path); this device keeps its edits, and "
                        + "doesn't sync until they have new numbers")
                return .differs(difference.seq)
            }
            return needsUpgrade ? .needsUpgrade : .same(valid)
        }
    }

    /// Raises the head of an earlier id, or writes a status for it if there is
    /// none.
    /// - Returns: false if someone else has changed the status.
    private func raise(
        _ device: DeviceID, to head: UInt64,
        _ reading: RemoteGraph.RecordReading<DeviceStatus>
    ) async throws -> Bool {
        var base: ETag?
        var status: DeviceStatus?
        if case .found(let version) = reading {
            base = version.etag
            if case .valid(let content) = version.content { status = content }
        }
        if status == nil {
            let record = try await store.devices().first { $0.device == device }
            status = DeviceStatus(
                graph: remote.graph, device: device, head: head,
                vector: record.flatMap { DeviceStatus.vector(encoded: $0.vector) } ?? [:],
                name: record?.name ?? "", program: "",
                retired: record?.retired.map { .init(wall: $0.wall, by: $0.by) })
        }
        status!.head = head
        let today = Date.now.formatted(.iso8601.year().month().day())
        status!.program = "restored by \(options.name) on \(today)"
        try await remote.addToDirectory([device])
        guard case .written = try await remote.write(status!, over: base) else { return false }
        return true
    }
}
