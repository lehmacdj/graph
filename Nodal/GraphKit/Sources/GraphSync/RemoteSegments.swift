import Darwin
import Foundation
import GraphEncryption
import GraphLog
import GraphLogStore
import GraphStore

/// The plaintext of an opened segment, in memory or in a temporary file that
/// has no name and goes when this is released.
public final class SegmentContent: Sendable {
    private enum Storage {
        case data(Data)
        case file(LocalFile, count: Int)
    }

    private let storage: Storage

    init(_ data: Data) { storage = .data(data) }

    fileprivate init(_ file: LocalFile, count: Int) { storage = .file(file, count: count) }

    /// The bytes, which can be read as long as the source is held.
    public func source() -> sending ByteSource {
        switch storage {
        case .data(let data): return ByteSource(data)
        case .file(let file, let count):
            return ByteSource(count: count) { range in
                var bytes = Data(capacity: range.count)
                while bytes.count < range.count {
                    let piece = try file.read(
                        upTo: range.count - bytes.count, at: range.lowerBound + bytes.count)
                    guard !piece.isEmpty else {
                        throw GraphStoreError.fileSystem(path: file.path, errno: EIO)
                    }
                    bytes.append(piece)
                }
                return bytes
            }
        }
    }
}

extension RemoteGraph {
    /// How many segments the engine fetches at once. A new device may have to
    /// fetch very many small ones, so its speed depends on this. How much memory
    /// they take together has a limit of its own (`Discovery.memoryLimit`).
    public static let fetchesInFlight = 16

    /// Hands on the segments in the log of a device, or in every log, page by
    /// page in the order of their names, with the names there that no segment
    /// has, such as one that starts at position 0.
    ///
    /// - Parameter position: only segments whose last position is above it.
    func forEachSegmentPage(
        of device: DeviceID?, above position: UInt64 = 0,
        isolation: isolated (any Actor)? = #isolation,
        _ body: (_ segments: [RemoteSegment], _ otherNames: [String]) async throws -> Void
    ) async throws {
        var prefix = "ops/v1/"
        var start: String?
        if let device {
            prefix += "\(device.hex)/"
            let digits = String(position)
            // "." sorts after "-" and before every digit, and no object has this
            // name, so it doesn't matter whether the start is inclusive.
            start = root + prefix + String(repeating: "0", count: 20 - digits.count) + digits + "."
        }
        try await store.forEachPage(prefix: root + prefix, startAfter: start) { page in
            var segments: [RemoteSegment] = []
            var otherNames: [String] = []
            for object in page.objects {
                let path = String(object.key.dropFirst(root.count))
                if case .segment(let device, let positions, let tag) = ObjectName(path: path) {
                    segments.append(RemoteSegment(
                        device: device, positions: positions, tag: tag, size: object.size))
                } else {
                    otherNames.append(path)
                }
            }
            try await body(segments, otherNames)
        }
    }

    public enum SegmentReading: Sendable {
        case opened(SegmentContent)
        /// It is gone, for example because it was merged into another.
        case absent
        /// One download was junk. That may be damage from transit, so only a
        /// second one says that the object is.
        case junk(JunkObject)
        /// It is larger than any segment, so it isn't downloaded.
        case tooLarge
    }

    static let largestSegment = Int64(
        EnvelopeHeader.objectLength(forContentOf: LogSegment.maximumSize))

    /// Larger envelopes are fetched in parts, each of this size, into a file.
    static let partSize: Int64 = 4 * 1_024 * 1_024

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
        guard segment.size <= Self.largestSegment else { return .tooLarge }
        do {
            if segment.size <= partSize {
                guard let object = try await store.get(key(segment.name)) else { return .absent }
                return .opened(SegmentContent(try keys.open(object.data, as: segment.name)))
            }
            // Another writer may put the same segment there again, in another
            // envelope. The parts must come from one, so begin again then.
            for attempt in 1...retries.attempts {
                guard let info = try await store.head(key(segment.name)) else { return .absent }
                guard info.size <= Self.largestSegment else { return .tooLarge }
                let (reading, file, count) = try await fetchParts(
                    segment.name, of: info, cache: cache, partSize: partSize)
                switch reading {
                case .complete: return .opened(SegmentContent(file, count: count))
                case .absent: return .absent
                case .changed: try await retries.pause(attempt)
                }
            }
            throw ObjectStoreError.replacedDuringDownload(segment.name.path)
        } catch let junk as JunkObject {
            return .junk(junk)
        }
    }

    private func fetchParts(
        _ name: ObjectName, of info: ObjectInfo, cache: URL, partSize: Int64
    ) async throws -> (PartsResult, LocalFile, count: Int) {
        let file = try LocalFile(
            cache.appending(path: "segment-\(UUID().uuidString)").path,
            O_RDWR | O_CREAT | O_EXCL)
        // Nothing needs the name any more, so a crash leaves no file behind.
        unlink(file.path)
        var count = 0
        let result = try await readParts(name, of: info, partSize: partSize) {
            try file.write($0)
            count += $0.count
        }
        return (result, file, count)
    }

    enum PartsResult { case complete, changed, absent }

    /// Downloads one version of an object in parts, and hands on its content
    /// piece by piece. That is valid only once this returns `complete`.
    func readParts(
        _ name: ObjectName, of info: ObjectInfo, partSize: Int64, write: (Data) throws -> Void
    ) async throws -> PartsResult {
        var opener = try EnvelopeOpener(name: name, length: Int(info.size), keys: keys)
        var start: Int64 = 0
        while start < info.size {
            let range = start..<min(start + partSize, info.size)
            switch try await part(name, range, info.etag) {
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

extension ObjectStoreError {
    static func replacedDuringDownload(_ name: String) -> ObjectStoreError {
        .invalidResponse("\(name) was replaced again and again while it was downloaded")
    }
}
