import Darwin
import Foundation
import GraphEncryption
import GraphLog
import GraphStore

/// A segment in the bucket, as a listing shows it.
public struct RemoteSegment: Sendable, Hashable {
    public var device: DeviceID
    public var seqs: ClosedRange<UInt64>
    public var tag: TagPrefix
    public var size: Int64
    public var etag: ETag

    public var name: ObjectName { .segment(device: device, seqs: seqs, tag: tag) }
}

/// The plaintext of an opened segment, in memory or in a temporary file that
/// has no name and goes when this is released.
public final class SegmentContent: Sendable {
    private enum Storage {
        case data(Data)
        case file(fd: Int32, path: String, count: Int)
    }

    private let storage: Storage

    init(_ data: Data) { storage = .data(data) }

    /// Takes over the descriptor.
    fileprivate init(fd: Int32, path: String, count: Int) {
        storage = .file(fd: fd, path: path, count: count)
    }

    deinit {
        if case .file(let fd, _, _) = storage { close(fd) }
    }

    /// The bytes, which can be read as long as the source is held.
    public func source() -> sending ByteSource {
        switch storage {
        case .data(let data): return ByteSource(data)
        case .file(let fd, let path, let count):
            return ByteSource(count: count) { [self] range in
                try withExtendedLifetime(self) {
                    var bytes = Data(count: range.count)
                    var done = 0
                    while done < range.count {
                        let n = bytes.withUnsafeMutableBytes {
                            pread(
                                fd, $0.baseAddress! + done, range.count - done,
                                off_t(range.lowerBound + done))
                        }
                        if n < 0, errno == EINTR { continue }
                        guard n > 0 else {
                            throw GraphStoreError.fileSystem(
                                path: path, errno: n < 0 ? errno : EIO)
                        }
                        done += n
                    }
                    return bytes
                }
            }
        }
    }
}

extension RemoteGraph {
    /// What a device's prefix holds.
    public struct SegmentListing: Sendable, Equatable {
        /// In order of name, so by their last seq.
        public var segments: [RemoteSegment] = []
        /// Names there that no segment has, such as one that starts at seq 0.
        public var otherNames: [String] = []
    }

    /// The segments of the device whose last seq is above `seq`.
    public func segments(of device: DeviceID, above seq: UInt64) async throws -> SegmentListing {
        let prefix = "ops/v1/\(device.hex)/"
        let digits = String(seq)
        // "." sorts after "-" and before every digit, and no object has this
        // name, so it doesn't matter whether the start is inclusive.
        let start = prefix + String(repeating: "0", count: 20 - digits.count) + digits + "."
        var result = SegmentListing()
        for object in try await store.listAll(
            prefix: root + prefix, startAfter: root + start
        ).objects {
            let path = String(object.key.dropFirst(root.count))
            if case .segment(device, let seqs, let tag) = ObjectName(path: path) {
                result.segments.append(RemoteSegment(
                    device: device, seqs: seqs, tag: tag, size: object.size, etag: object.etag))
            } else {
                result.otherNames.append(path)
            }
        }
        return result
    }

    public enum SegmentReading: Sendable {
        case opened(SegmentContent)
        /// It is gone, for example because it was merged into another.
        case absent
        /// One download was junk. That may be damage from transit, so only a
        /// second one says that the object is.
        case junk(JunkObject)
    }

    public enum CheckedSegment: Sendable {
        case valid(SegmentContent)
        /// It is gone, for example because it was merged into another.
        case absent
        case junk(String)
        case newerVersion
    }

    /// Downloads a segment, a second time if the first is junk, and checks it.
    func openChecked(_ segment: RemoteSegment, cache: URL) async throws -> CheckedSegment {
        var reading = try await fetch(segment, cache: cache)
        if case .junk = reading {
            try await retries.pause(1)
            reading = try await fetch(segment, cache: cache)
        }
        switch reading {
        case .absent: return .absent
        case .junk(let junk): return .junk(junk.description)
        case .opened(let content):
            switch try LogSegment.read(
                content.source(), graph: graph, device: segment.device, seqs: segment.seqs)
            {
            case .invalid(let reason): return .junk(reason)
            case .newerVersion: return .newerVersion
            case .valid: return .valid(content)
            }
        }
    }

    /// Envelopes over this size are fetched in parts, each of this size, into
    /// a file.
    static let partSize: Int64 = 8 * 1_024 * 1_024

    /// Downloads and opens a segment. Whether its plaintext is a segment is
    /// for `LogSegment.read` to say.
    ///
    /// - Parameter cache: an existing directory for the file of a large one.
    public func fetch(
        _ segment: RemoteSegment, cache: URL
    ) async throws -> SegmentReading {
        try await fetch(segment, cache: cache, partSize: Self.partSize)
    }

    func fetch(
        _ segment: RemoteSegment, cache: URL, partSize: Int64
    ) async throws -> SegmentReading {
        do {
            if segment.size <= partSize {
                guard let object = try await store.get(key(segment.name)) else { return .absent }
                return .opened(SegmentContent(try keys.open(object.data, as: segment.name)))
            }
            return try await fetchInParts(segment, cache: cache, partSize: partSize)
        } catch let junk as JunkObject {
            return .junk(junk)
        }
    }

    private func fetchInParts(
        _ segment: RemoteSegment, cache: URL, partSize: Int64
    ) async throws -> SegmentReading {
        // Another writer may put the same segment there again, in another
        // envelope. The parts must come from one, so begin again then.
        var (etag, size) = (segment.etag, segment.size)
        for _ in 0..<retries.attempts {
            switch try await fetchParts(
                segment.name, size: size, etag: etag, cache: cache, partSize: partSize)
            {
            case .bytes(let content): return .opened(content)
            case .absent: return .absent
            case .changed:
                guard let info = try await store.head(key(segment.name)) else { return .absent }
                (etag, size) = (info.etag, info.size)
            }
        }
        throw ObjectStoreError.invalidResponse(
            "\(segment.name.path) was replaced again and again while it was downloaded")
    }

    private enum PartsReading {
        case bytes(SegmentContent)
        case changed
        case absent
    }

    private func fetchParts(
        _ name: ObjectName, size: Int64, etag: ETag, cache: URL, partSize: Int64
    ) async throws -> PartsReading {
        let path = cache.appending(path: "segment-\(UUID().uuidString)").path
        let fd = open(path, O_RDWR | O_CREAT | O_EXCL | O_CLOEXEC, 0o600)
        guard fd >= 0 else { throw GraphStoreError.fileSystem(path: path, errno: errno) }
        // Nothing needs the name any more, so a crash leaves no file behind.
        unlink(path)
        let file = FileHandle(fileDescriptor: fd, closeOnDealloc: false)
        var isKept = false
        defer { if !isKept { close(fd) } }
        var count = 0
        switch try await readParts(name, size: size, etag: etag, partSize: partSize, write: {
            try file.write(contentsOf: $0)
            count += $0.count
        }) {
        case .absent: return .absent
        case .changed: return .changed
        case .complete: break
        }
        isKept = true
        return .bytes(SegmentContent(fd: fd, path: path, count: count))
    }

    enum PartsResult { case complete, changed, absent }

    /// Downloads one version of an object in parts, and hands on its content
    /// piece by piece. That is valid only once this returns `complete`.
    func readParts(
        _ name: ObjectName, size: Int64, etag: ETag, partSize: Int64,
        write: (Data) throws -> Void
    ) async throws -> PartsResult {
        var opener = try EnvelopeOpener(name: name, length: Int(size), keys: keys)
        var start: Int64 = 0
        while start < size {
            let range = start..<min(start + partSize, size)
            switch try await part(name, range, etag) {
            case .changed: return .changed
            case .absent: return .absent
            case .bytes(let bytes): try write(try opener.open(bytes))
            }
            start = range.upperBound
        }
        try opener.finish()
        return .complete
    }

    /// One part, asked for again if the connection fails, so that an
    /// interruption costs one part and not the whole.
    private func part(
        _ name: ObjectName, _ range: Range<Int64>, _ etag: ETag
    ) async throws -> RangeResult {
        var attempt = 0
        while true {
            do {
                return try await store.get(key(name), range: range, of: etag)
            } catch let error as ObjectStoreError where error.mayHaveWritten {
                attempt += 1
                guard attempt < retries.attempts else { throw error }
                try await retries.pause(attempt)
            }
        }
    }
}
