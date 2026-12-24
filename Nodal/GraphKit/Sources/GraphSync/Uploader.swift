import Foundation
import GraphEncryption
import GraphLog
import GraphLogStore
import GraphStore

/// Uploads segments of changes, each after the blobs that they name
/// (docs/storage-sync-next/discovery-and-upload.md, Upload). One of these lives
/// as long as its engine runs.
///
/// Only for a key that is known to be the graph's (see `KeyFinder`).
actor Uploader {
    let remote: RemoteGraph
    let store: LogStore
    private let discovery: Discovery
    private let options: EngineOptions

    /// This device's status as it was last read or written.
    private struct OwnStatus {
        /// Nil if there is none.
        var etag: ETag?
        /// Nil also if it is junk.
        var content: DeviceStatus?
        /// Without a usable status, the last position in the log, so that others
        /// who had read that far don't miss what comes next.
        var count: UInt64
    }

    /// Nil if it has to be read (again).
    private var own: OwnStatus?
    /// Whether the directory lists this device.
    private var isListed = false
    /// When the status was last compared with what it would be, and the version
    /// of the database then.
    private var compared: (at: ContinuousClock.Instant, version: [Int64])?

    init(remote: RemoteGraph, store: LogStore, discovery: Discovery, options: EngineOptions) {
        self.remote = remote
        self.store = store
        self.discovery = discovery
        self.options = options
    }

    // MARK: Sending changes

    /// What came of an upload.
    struct Report: Sendable, Equatable {
        var sent = 0
        /// Changes that are kept back, each with a notice.
        var heldBack = 0
    }

    /// The status is written at least after so many segments or changes, so that
    /// a long upload becomes visible bit by bit.
    static let segmentsPerStatus = 16
    static let changesPerStatus = 50_000

    /// Uploads every change that isn't sent when it begins, and announces them,
    /// so that it ends also while a program goes on writing. Whatever stops
    /// it in between, the changes are still marked as not sent, and the next
    /// call sends them again after the count that the status has then. What is in
    /// the bucket already stays there, which does no harm.
    func send() async throws -> Report {
        let newest = try await store.unsentChanges().newest
        return try await whileStatusChanges { try await sendOnce(through: newest) }
    }

    private func sendOnce(through newest: Int64) async throws -> Report {
        var report = Report()
        guard try await store.syncState().mayUpload else { return report }
        var position = try await statusToReplace().count
        var last: Int64 = 0
        var unreadable: [ContentHash: String] = [:]
        var heldBack: [String: String] = [:]
        var sent: [SentSegment] = []
        var missing: Set<ContentHash> = []
        let file = options.cache.appending(path: "plaintext-\(UUID().uuidString)")
        defer { unlink(file.path) }
        while true {
            let (segment, more) = try await store.nextSegment(
                after: last, through: newest, at: position + 1, without: Set(unreadable.keys),
                file: file)
            for change in more {
                heldBack[change.name] = change.blob.flatMap { unreadable[$0] } ?? change.reason
            }
            guard let segment else { break }
            // A client may have asked for a repair meanwhile.
            guard try await store.syncState().mayUpload else { return report }
            do {
                let (name, lacks) = try await upload(segment)
                missing.formUnion(lacks)
                sent.append(SentSegment(segment: name, changes: segment.changes))
                position = segment.positions.upperBound
            } catch let blocked as UploadBlocked {
                if let blob = blocked.blob {
                    unreadable[blob] = blocked.reason
                    continue  // without the changes that name it
                }
                heldBack[try await store.changeID(segment.changes[0]).hex] = blocked.reason
            }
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
        try await setNotices(heldBack)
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
        status.count = sent.last!.segment.positions.upperBound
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
    func updateStatus() async throws {
        try await whileStatusChanges { try await updateStatusOnce() }
    }

    private func updateStatusOnce() async throws {
        let state = try await store.syncState()
        guard state.mayUpload else { return }
        let own = try await statusToReplace()
        let isDue = compared.map {
            options.now() - $0.at >= .seconds(3_600) && $0.version != state.version
        } ?? true
        guard isDue || own.content?.name != options.deviceName() else { return }
        let status = try await status(over: own)
        if status != own.content {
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
        DeviceStatus(
            graph: remote.graph, device: try await store.deviceID(), count: old.count,
            lastIDs: try await store.lastIDs(
                announcing: changes, keeping: old.content?.lastIDs ?? []),
            name: options.deviceName(), program: options.program)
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

    // MARK: Objects

    /// Why changes can't be uploaded now. The others can.
    struct UploadBlocked: Error, Equatable {
        /// What keeps them back: those that name this blob, or the only change
        /// of the segment.
        var blob: ContentHash?
        /// Follows a colon.
        var reason: String
    }

    /// - Returns: also the blobs that neither this device nor the bucket has.
    ///   They don't hold up the changes that name them.
    func upload(
        _ segment: PreparedSegment
    ) async throws -> (LogSegment.Listed, missing: Set<ContentHash>) {
        let missing = try await upload(segment.blobs)
        var tagger = remote.keys.segmentTagger
        func name() -> ObjectName {
            .segment(device: segment.device, positions: segment.positions, tag: tagger.tagPrefix)
        }
        switch segment.content {
        case .data(let content):
            tagger.update(content)
            try await remote.put(.data(try remote.keys.seal(content, as: name())), as: name())
        case .file(let url):
            // One change that is too large for its connection, or for the disk
            // here, must not stop all that follow it.
            do {
                let file = try LocalFile(url.path, O_RDONLY)
                while case let piece = try file.read(upTo: 1_024 * 1_024), !piece.isEmpty {
                    tagger.update(piece)
                }
                try await remote.putSealed(url, as: name(), cache: options.cache)
            } catch {
                try rethrowCancellation(error)
                throw UploadBlocked(blob: nil, reason: "\(error)")
            }
        }
        return (LogSegment.Listed(positions: segment.positions, tag: tagger.tagPrefix), missing)
    }

    /// Uploads those of the blobs that the bucket lacks.
    /// - Returns: those that are missing here too.
    private func upload(_ blobs: Set<ContentHash>) async throws -> Set<ContentHash> {
        var missing: Set<ContentHash> = []
        for blob in blobs.sorted() {
            if try await remote.has(blob) { continue }
            do {
                if try await remote.upload(blob, from: store.blobs, cache: options.cache) { continue }
            } catch GraphStoreError.fileSystem(let path, let code)
                where path.hasPrefix(store.blobs.root.path)
            {
                throw UploadBlocked(
                    blob: blob,
                    reason: "the file \(path) can't be read: \(String(cString: strerror(code))) "
                        + "(errno \(code)). If you delete it, they sync without it "
                        + "(unreadable-blob)")
            } catch {
                try rethrowCancellation(error)
                throw UploadBlocked(
                    blob: blob,
                    reason: "the file \(store.blobs.url(for: blob).path) can't be uploaded now: "
                        + "\(error)")
            }
            missing.insert(blob)
        }
        return missing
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
