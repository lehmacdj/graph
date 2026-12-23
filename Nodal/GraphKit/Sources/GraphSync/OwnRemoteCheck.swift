import Foundation
import GraphEncryption
import GraphLog
import GraphLogStore
import GraphStore

/// Compares what the bucket holds under this device's id with the database
/// (docs/storage-sync-next/copies-and-device-identity.md, The own-remote
/// check). It writes nothing but notices. The engine runs it when it starts,
/// once a day, and when its own status isn't what it expects, and then acts on
/// what it finds.
public struct OwnRemoteCheck: Sendable {
    let remote: RemoteGraph
    let store: LogStore
    /// Where large segments are kept while they are read.
    let cache: URL
    /// For how long it lists again because segments disappear.
    var listingLimit: Duration = .seconds(30)

    public init(remote: RemoteGraph, store: LogStore, cache: URL) {
        self.remote = remote
        self.store = store
        self.cache = cache
    }

    public enum Finding: Sendable, Equatable {
        /// The device's own status is retired, or was once read as retired.
        case retired(RemoteGraph.RecordReading<DeviceStatus>)
        /// Another database wrote under this device's id, so this one must
        /// take a new one before it applies or uploads anything.
        case copy(reason: String)
        /// The own status has a newer format.
        case newerStatus(UInt64)
        case own(Own)
    }

    public struct Own: Sendable, Equatable {
        /// As the check read it, for a write over this version.
        public var status: RemoteGraph.RecordReading<DeviceStatus>
        /// The head there, 0 if there is no readable status.
        public var head: UInt64
        /// The last seq through which valid segments hold this database's
        /// operations without a gap from `announced` on.
        public var confirmed: UInt64
        /// The segment that ends there, if one does.
        public var segment: RemoteSegment?
        /// Announced operations that no valid segment holds, in two listings.
        /// A device that doesn't keep the full log looks only at the last one.
        public var missing: [ClosedRange<UInt64>]
    }

    public func run() async throws -> Finding {
        let history = try await store.ownHistory()
        let status = try await remote.status(of: history.device)
        var head: UInt64 = 0
        if case .found(let version) = status {
            switch version.content {
            case .valid(let content):
                if content.retired != nil { return .retired(status) }
                head = content.head
            case .newerVersion(let version): return .newerStatus(version)
            case .junk: break
            }
        }
        if history.isRetired { return .retired(status) }
        guard head <= history.last else {
            return .copy(
                reason: "its status announces change \(head), and this database has written only "
                    + "\(history.last)")
        }
        let first: Pass
        switch try await pass(history) {
        case .copy(let reason): return .copy(reason: reason)
        case .own(let pass): first = pass
        }
        var last = first
        if !first.missing.isEmpty {
            // A listing of several pages can miss a segment that is merged
            // meanwhile.
            switch try await pass(history) {
            case .copy(let reason): return .copy(reason: reason)
            case .own(let pass): last = pass
            }
        }
        return .own(Own(
            status: status, head: head, confirmed: last.confirmed, segment: last.segment,
            missing: Self.intersection(first.missing, last.missing)))
    }

    private struct Pass {
        var confirmed: UInt64
        var segment: RemoteSegment?
        var missing: [ClosedRange<UInt64>]
    }

    private enum PassResult {
        case copy(String)
        case own(Pass)
    }

    /// Lists the segments and compares them, again if one disappears.
    private func pass(_ history: OwnHistory) async throws -> PassResult {
        let start = ContinuousClock.now
        var attempt = 0
        while true {
            if let result = try await passOnce(history) { return result }
            guard start.duration(to: .now) < listingLimit else {
                throw ObjectStoreError.invalidResponse(
                    "This device's segments changed again and again while they were downloaded "
                        + "(listing-unstable)")
            }
            attempt += 1
            if attempt > 1 { try await remote.retries.pause(1) }
        }
    }

    /// Nil if a listed segment was gone.
    private func passOnce(_ history: OwnHistory) async throws -> PassResult? {
        let announced = history.announced
        let first = history.keepsFullLog || announced == 0 ? 0 : announced - 1
        let listing = try await remote.segments(of: history.device, above: first)
        for name in listing.otherNames {
            try await store.addNotice(
                .invalidSegment, "the object \(name) in the remote isn't a segment")
        }
        var valid: [RemoteSegment] = []
        for segment in listing.segments {
            // The names below say enough, and so does the own last upload,
            // unless something was written there since.
            let isOwnUpload = segment.name.path == history.segment
                && segment.etag.rawValue == history.segmentETag
            if segment.seqs.upperBound < announced || isOwnUpload {
                valid.append(segment)
                continue
            }
            switch try await read(segment) {
            case .absent: return nil
            case .junk(let reason):
                try await store.addNotice(
                    .invalidSegment,
                    "the segment \(segment.name.path) can't be used: \(reason)")
            case .newerVersion:
                return .copy("a newer program uploaded \(segment.name.path)")
            case .valid(.foreign(let seq, let announced)):
                if let announced { try await reportTwoHistories(announced, segment) }
                return .copy("\(segment.name.path) holds another change \(seq)")
            case .valid(.twoHistories(let seq)):
                try await reportTwoHistories(seq, segment)
            case .valid(.same): valid.append(segment)
            }
        }
        return .own(Self.judge(valid, history))
    }

    private func reportTwoHistories(_ seq: UInt64, _ segment: RemoteSegment) async throws {
        try await store.addNotice(
            .copyDiverged,
            "the remote holds another change \(seq) of device \(segment.device.hex) than this "
                + "database has announced, in \(segment.name.path), so other devices apply none "
                + "from there on")
    }

    private static func judge(_ segments: [RemoteSegment], _ history: OwnHistory) -> Pass {
        let announced = history.announced
        let sorted = segments.sorted { $0.seqs.lowerBound < $1.seqs.lowerBound }
        var confirmed = announced
        for segment in sorted where segment.seqs.lowerBound <= confirmed + 1 {
            confirmed = max(confirmed, segment.seqs.upperBound)
        }
        var missing: [ClosedRange<UInt64>] = []
        if announced > 0 {
            var next = history.keepsFullLog ? 1 : announced
            for segment in sorted where next <= announced {
                if segment.seqs.lowerBound > next {
                    missing.append(next...min(segment.seqs.lowerBound - 1, announced))
                }
                next = max(next, segment.seqs.upperBound + 1)
            }
            if next <= announced { missing.append(next...announced) }
        }
        return Pass(
            confirmed: confirmed, segment: segments.first { $0.seqs.upperBound == confirmed },
            missing: missing)
    }

    private enum Reading {
        case absent
        case junk(String)
        case newerVersion
        case valid(LogStore.OwnComparison)
    }

    /// Fetches junk twice, since the first may be damage from transit.
    private func read(_ segment: RemoteSegment) async throws -> Reading {
        var reading = try await remote.fetch(segment, cache: cache)
        if case .junk = reading {
            try await remote.retries.pause(1)
            reading = try await remote.fetch(segment, cache: cache)
        }
        switch reading {
        case .absent: return .absent
        case .junk(let junk): return .junk(junk.description)
        case .opened(let content):
            switch try LogSegment.read(
                content.source(), graph: remote.graph, device: segment.device, seqs: segment.seqs)
            {
            case .invalid(let reason): return .junk(reason)
            case .newerVersion: return .newerVersion
            case .valid:
                return .valid(try await store.compareOwn(
                    content.source(), of: segment.device, seqs: segment.seqs))
            }
        }
    }

    /// The seqs that are in both. Each list is in order and without overlaps.
    static func intersection(
        _ a: [ClosedRange<UInt64>], _ b: [ClosedRange<UInt64>]
    ) -> [ClosedRange<UInt64>] {
        a.flatMap { range in
            b.filter { $0.overlaps(range) }.map { $0.clamped(to: range) }
        }
    }
}
