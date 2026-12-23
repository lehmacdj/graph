import Foundation
import GraphEncryption
import GraphLog
import GraphLogStore
import GraphStore

/// Keeps what the bucket holds of this device in step with its database: it
/// acts on what the own-remote check finds, uploads the own changes, and
/// announces them in the device's status, whose only writer it is
/// (docs/storage-sync-next/discovery-and-upload.md, Upload).
///
/// It may be stopped between any two requests or transactions. The check of the
/// next one finds how far this one came.
public actor Uploader {
    public struct Options: Sendable {
        /// Shown to other devices.
        public var name: String
        /// The program and system, such as "graph-syncd 0.4, macOS 27.1".
        public var program: String
        /// Where large objects are kept while they are sealed.
        public var cache: URL

        public init(name: String, program: String, cache: URL) {
            self.name = name
            self.program = program
            self.cache = cache
        }
    }

    public enum State: Sendable, Equatable {
        /// Discovery and uploads may go on.
        case ready
        case retired(DeviceStatus?)
        /// A newer program wrote the own status.
        case needsUpgrade
        /// The tables are being rebuilt, so nothing was written to the bucket.
        /// This database isn't a copy, and may download.
        case rebuilding
        /// The bucket lost changes that can't be uploaded again now. A notice
        /// says why.
        case blocked
    }

    public enum Outcome: Sendable, Equatable {
        case done
        case stopped(State)
        /// A notice says why.
        case blocked
    }

    let remote: RemoteGraph
    let store: LogStore
    let options: Options
    /// The own status as last read or written. Nil if there is none.
    private var status: (etag: ETag, content: DeviceStatus?)?
    /// What `sendWaitingChanges` remembers.
    var waiting = WaitingUploads()

    public init(remote: RemoteGraph, store: LogStore, options: Options) {
        self.remote = remote
        self.store = store
        self.options = options
    }

    /// The version of the own status that discovery expects.
    public var statusETag: ETag? { status?.etag }

    // MARK: The own-remote check

    /// Runs the own-remote check, and does what follows from it. Discovery and
    /// uploads wait until it has said `ready` once.
    public func check() async throws -> State {
        while true {
            let history = try await store.ownHistory()
            do {
                switch try await OwnRemoteCheck(
                    remote: remote, store: store, cache: options.cache).run()
                {
                case .copy: try await store.leaveIdentity(history.device)
                case .newerStatus: return .needsUpgrade
                case .retired(let reading):
                    var retired: DeviceStatus?
                    if case .found(let version) = reading,
                        case .valid(let content) = version.content
                    {
                        retired = content
                        try await store.record(DeviceRecord(content, seen: version.lastModified))
                    }
                    return .retired(retired)
                case .own(let own):
                    if try await store.maintenance() != nil { return .rebuilding }
                    if let state = try await settle(own, history) { return state }
                }
            } catch LogStoreError.identityChanged {
                continue
            } catch let blocked as UploadBlocked {
                try await store.addNotice(
                    .uploadBlocked, "\(Self.ownBlocked), because \(blocked.reason)")
                return .blocked
            }
        }
    }

    /// Repairs and announces what the check found, with one write of the
    /// status. Nil if the check has to run again.
    private func settle(
        _ own: OwnRemoteCheck.Own, _ history: OwnHistory
    ) async throws -> State? {
        switch own.status {
        case .found(let version):
            guard case .valid(let content) = version.content else {
                status = (version.etag, nil)
                break
            }
            status = (version.etag, content)
        case .absent, .unchanged: status = nil
        }
        for range in own.missing where try await !store.logHolds(range, of: history.device) {
            try await store.addNotice(
                .changesLost,
                "the remote lost \(Self.describe(own.missing)) of this device's changes, which "
                    + "this device no longer holds; run ge sync restore on a device that keeps "
                    + "the full history")
            try await store.leaveIdentity(history.device)
            return nil
        }
        var lost = own.missing
        // The head is this database's own announcement, since no segment
        // differs, so the bucket lost what it covers beyond the segments.
        if own.head > own.confirmed { lost.append((own.confirmed + 1)...own.head) }
        let head = max(own.confirmed, own.head)
        var segment = own.segment
        for range in lost {
            let last = try await upload(range, of: history.device, isHistory: true)
            if let last, last.seqs.upperBound == head { segment = last }
        }
        if !lost.isEmpty {
            // Blobs may be gone as well.
            try await store.setNeedsBlobRepair(true)
            try await remote.addToDirectory([history.device])
        }
        guard try await announce(head, of: history.device, segment) else { return nil }
        if !lost.isEmpty {
            try await store.addNotice(
                .remoteRepaired,
                "the remote had lost \(Self.describe(lost)) of this device's changes; they "
                    + "were uploaded again from this device")
        }
        return .ready
    }

    private static func describe(_ ranges: [ClosedRange<UInt64>]) -> String {
        let count = ranges.reduce(0) { $0 + $1.count }
        let seqs = ranges.map {
            $0.count == 1 ? "\($0.lowerBound)" : "\($0.lowerBound) to \($0.upperBound)"
        }
        return "\(count) (seqs \(seqs.joined(separator: ", ")))"
    }

    // MARK: The status

    /// Writes the status with this head if it doesn't say the same already, and
    /// records the head. Never writes a head below the one that is there.
    /// - Returns: false if someone else has changed the status, so that the
    ///   check has to run.
    private func announce(
        _ head: UInt64, of device: DeviceID, _ segment: RemoteSegment?
    ) async throws -> Bool {
        let content = DeviceStatus(
            graph: remote.graph, device: device, head: head,
            vector: try await store.versionVector(), name: options.name,
            program: options.program)
        if status?.content != content {
            if status == nil { try await remote.addToDirectory([device]) }
            switch try await remote.write(content, over: status?.etag) {
            case .changed: return false
            case .written(let etag): status = (etag, content)
            }
        }
        let recorded = try await store.ownHistory()
        if recorded.announced != head || recorded.segment != segment?.name.path
            || recorded.segmentETag != segment?.etag.rawValue
        {
            try await store.recordAnnounced(
                head, of: device, segment: segment.map { ($0.name.path, $0.etag.rawValue) })
        }
        return true
    }

    /// Writes the status again if the version vector or the name has changed.
    public func refreshStatus() async throws -> Outcome {
        let history = try await store.ownHistory()
        var segment: RemoteSegment?
        if let name = history.segment, let etag = history.segmentETag,
            case .segment(let device, let seqs, let tag) = ObjectName(path: name)
        {
            segment = RemoteSegment(
                device: device, seqs: seqs, tag: tag, size: 0, etag: ETag(rawValue: etag))
        }
        if try await announce(history.announced, of: history.device, segment) { return .done }
        let state = try await check()
        return state == .ready ? .done : .stopped(state)
    }

    // MARK: Uploads

    /// Uploads and announces the own changes through the latest cut, which
    /// stays the end of this upload whatever is written meanwhile. Call it only
    /// after `check` has said `ready`.
    public func upload() async throws -> Outcome {
        let cut = try await store.ownHistory()
        while true {
            let history = try await store.ownHistory()
            guard history.device == cut.device, history.announced < cut.cut else { return .done }
            var isAnnounced = false
            do {
                if status == nil {
                    // Its status exists before its first segment.
                    isAnnounced = try await announce(history.announced, of: history.device, nil)
                } else {
                    isAnnounced = true
                }
                if isAnnounced {
                    let segment = try await upload(
                        (history.announced + 1)...cut.cut, of: history.device, isHistory: false)
                    try await store.dropNotices(.uploadBlocked, starting: Self.ownBlocked)
                    isAnnounced = try await announce(
                        segment!.seqs.upperBound, of: history.device, segment)
                }
            } catch let blocked as UploadBlocked {
                if let segment = blocked.uploaded {
                    _ = try await announce(segment.seqs.upperBound, of: history.device, segment)
                }
                try await store.addNotice(
                    .uploadBlocked, "\(Self.ownBlocked), because \(blocked.reason)")
                return .blocked
            } catch LogStoreError.identityChanged {
                isAnnounced = false
            }
            if !isAnnounced {
                let state = try await check()
                guard state == .ready else { return .stopped(state) }
            }
        }
    }

    /// How the `upload blocked` notices of the changes under the current id
    /// start.
    private static let ownBlocked = "this device's edits aren't syncing"

    struct UploadBlocked: Error {
        /// Follows "because".
        var reason: String
        /// The last segment before what blocks.
        var uploaded: RemoteSegment?
    }

    /// Uploads the operations in segments, each after its blobs.
    /// - Returns: the last segment.
    @discardableResult
    func upload(
        _ seqs: ClosedRange<UInt64>, of device: DeviceID, isHistory: Bool
    ) async throws -> RemoteSegment? {
        var last: RemoteSegment?
        var start = seqs.lowerBound
        while start <= seqs.upperBound {
            let file = options.cache.appending(path: "upload-\(UUID().uuidString)")
            defer { try? FileManager.default.removeItem(at: file) }
            switch try await store.nextSegment(
                of: device, from: start, through: seqs.upperBound, isHistory: isHistory, file: file)
            {
            case .missing(let seq):
                throw LogStoreError.incompleteLog(device: device, seq: seq)
            case .malformed(let seq, let reason):
                throw UploadBlocked(
                    reason: "its change \(seq) is malformed: \(reason). Update the program "
                        + "(malformed-own-change)",
                    uploaded: last)
            case .segment(let segment):
                do {
                    try await upload(segment.blobs)
                } catch var blocked as UploadBlocked {
                    blocked.uploaded = last
                    throw blocked
                }
                last = try await upload(segment)
                start = segment.seqs.upperBound + 1
            }
        }
        return last
    }

    private func upload(_ segment: PreparedSegment) async throws -> RemoteSegment {
        var tagger = remote.keys.segmentTagger
        let etag: ETag
        let name: ObjectName
        let size: Int
        switch segment.content {
        case .data(let content):
            tagger.update(content)
            name = .segment(device: segment.device, seqs: segment.seqs, tag: tagger.tagPrefix)
            let envelope = try remote.keys.seal(content, as: name)
            size = envelope.count
            etag = try await remote.put(.data(envelope), as: name)
        case .file(let file):
            let handle = try FileHandle(forReadingFrom: file)
            defer { try? handle.close() }
            while let piece = try handle.read(upToCount: 1_024 * 1_024), !piece.isEmpty {
                tagger.update(piece)
            }
            name = .segment(device: segment.device, seqs: segment.seqs, tag: tagger.tagPrefix)
            (etag, size) = try await remote.putSealed(file, as: name, cache: options.cache)
        }
        return RemoteSegment(
            device: segment.device, seqs: segment.seqs, tag: tagger.tagPrefix, size: Int64(size),
            etag: etag)
    }

    /// Uploads those of the blobs that the bucket lacks. One that is lost doesn't
    /// hold up the changes that name it.
    func upload(_ blobs: Set<ContentHash>) async throws {
        for blob in blobs.sorted() {
            if try await remote.has(blob) { continue }
            do {
                if try await remote.upload(blob, from: store.blobs, cache: options.cache) {
                    continue
                }
            } catch GraphStoreError.fileSystem(let path, let code)
                where path == store.blobs.url(for: blob).path
            {
                // Any other file is the engine's own, and no reason to give up
                // the blob: a later pass tries again.
                throw UploadBlocked(
                    reason: "the file \(path) can't be read: \(String(cString: strerror(code))) "
                        + "(errno \(code)). If you delete it, they sync without it "
                        + "(unreadable-blob)")
            }
            try await store.addNotice(
                .dataLost,
                "the data \(blob.hex) of one of this device's changes is neither on this device "
                    + "nor in the remote; the change syncs without it")
        }
    }
}
