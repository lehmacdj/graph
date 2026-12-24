import Foundation
import GraphEncryption
import GraphLog
import GraphStore

/// A segment that is ready to be sealed and uploaded.
public struct PreparedSegment: Sendable {
    public enum Content: Sendable {
        case data(Data)
        /// Too large to hold in memory.
        case file(URL)
    }

    public var device: DeviceID
    public var positions: ClosedRange<UInt64>
    public var content: Content
    /// The numbers of the changes that it holds.
    public var changes: [Int64]
    /// The blobs that its changes refer to, which come first.
    public var blobs: Set<ContentHash>
}

/// A change that isn't uploaded now.
public struct HeldBackChange: Error, Equatable {
    /// Its id, or its number if that is damaged.
    public var name: String
    public var reason: String
}

/// What the sync engine reads from the log to upload it
/// (docs/storage-sync-next/discovery-and-upload.md, Upload).
extension LogStore {
    /// The next segment of the changes that aren't sent, in the order of their
    /// numbers, and those among them that are kept back.
    ///
    /// - Parameter last: the number of the last change that was prepared
    ///   before, or 0.
    /// - Parameter position: where the segment starts in this device's log.
    /// - Parameter unreadable: blobs whose files can't be read. The changes that
    ///   refer to one of them are kept back.
    /// - Parameter file: where the plaintext goes if it is large. The caller
    ///   deletes it.
    public func nextSegment(
        after last: Int64 = 0, at position: UInt64, without unreadable: Set<ContentHash> = [], file: URL
    ) throws -> (segment: PreparedSegment?, heldBack: [HeldBackChange]) {
        try read {
            let own = try tables.deviceID()
            var changes: [(n: Int64, bytes: ByteSource)] = []
            var heldBack: [HeldBackChange] = []
            var blobs: Set<ContentHash> = []
            var size = 128  // more than any header
            var last = last
            while let row = try db.row(
                """
                SELECT n, length, device FROM change WHERE not_sent = 1 AND n > ?
                ORDER BY n LIMIT 1
                """, [last])
            {
                let length = max(0, Int(row.int(1)))
                size += LogSegment.operationHeader(length: length).count + length
                if !changes.isEmpty, size > LogSegment.writtenSize { break }
                last = row.int(0)
                let named: Set<ContentHash>
                let bytes: ByteSource
                do {
                    (bytes, named) = try readForUpload(
                        last, isOwn: row.blob(2) == own.bytes, without: unreadable)
                } catch let change as HeldBackChange {
                    heldBack.append(change)
                    size -= LogSegment.operationHeader(length: length).count + length
                    continue
                }
                blobs.formUnion(named)
                changes.append((last, bytes))
            }
            guard !changes.isEmpty else { return (nil, heldBack) }
            let positions = position...(position + UInt64(changes.count) - 1)
            let header = LogSegment.header(
                graph: try tables.graphID(), device: own, positions: positions,
                count: changes.count)
            return (
                PreparedSegment(
                    device: own, positions: positions,
                    content: try content(header, changes.map(\.bytes), file),
                    changes: changes.map(\.n), blobs: blobs),
                heldBack
            )
        }
    }

    /// In memory, or in the file if a change is too large to share a segment.
    private func content(
        _ header: Data, _ changes: [ByteSource], _ file: URL
    ) throws -> PreparedSegment.Content {
        guard changes[0].count > LogSegment.writtenSize else {
            var content = header
            for bytes in changes {
                content.append(LogSegment.operationHeader(length: bytes.count))
                content.append(try bytes.read(0..<bytes.count))
            }
            return .data(content)
        }
        guard FileManager.default.createFile(atPath: file.path, contents: header) else {
            throw GraphStoreError.fileSystem(path: file.path, errno: errno)
        }
        let handle = try FileHandle(forWritingTo: file)
        defer { try? handle.close() }
        try handle.seekToEnd()
        for bytes in changes {
            try handle.write(contentsOf: LogSegment.operationHeader(length: bytes.count))
            for from in stride(from: 0, to: bytes.count, by: Self.batchSize) {
                let to = min(from + Self.batchSize, bytes.count)
                try handle.write(contentsOf: try bytes.read(from..<to))
            }
        }
        return .file(file)
    }

    /// A change of the log, with the blobs that it refers to. Throws a
    /// `HeldBackChange` if it can't be uploaded.
    private func readForUpload(
        _ change: Int64, isOwn: Bool = false, without unreadable: Set<ContentHash> = []
    ) throws -> (ByteSource, Set<ContentHash>) {
        var blobs: Set<ContentHash> = []
        let (bytes, verdict): (ByteSource, OperationVerdict)
        do {
            (bytes, verdict) = try readChange(change) { _, action in
                if case .setData(_, .content(let hash, _, inline: nil), _) = action {
                    blobs.insert(hash)
                }
            }
        } catch let error as LogStoreError {
            guard case .damagedChange(let name) = error else { throw error }
            throw HeldBackChange(name: name, reason: error.description)
        }
        if isOwn, let reason = verdict.problem {
            throw HeldBackChange(name: verdict.id!.hex, reason: reason)
        }
        if let blob = blobs.intersection(unreadable).min() {
            throw HeldBackChange(
                name: verdict.id!.hex,
                reason: "the file of its data \(blob.hex) can't be read (unreadable-blob)")
        }
        return (bytes, blobs)
    }

    /// The blobs that some of the changes in the log refer to, the damaged ones
    /// among these changes, and where to go on: call it with 0 first, and then
    /// with `next` until that is nil.
    public func blobsInLog(
        after last: Int64
    ) throws -> (blobs: Set<ContentHash>, damaged: [HeldBackChange], next: Int64?) {
        try read {
            let changes = try db.rows(
                "SELECT n FROM change WHERE n > ? AND length IS NOT NULL ORDER BY n LIMIT 1000",
                [last]
            ).map { $0.int(0) }
            var blobs: Set<ContentHash> = []
            var damaged: [HeldBackChange] = []
            for change in changes {
                do {
                    blobs.formUnion(try readForUpload(change).1)
                } catch let change as HeldBackChange {
                    damaged.append(change)
                }
            }
            return (blobs, damaged, changes.last)
        }
    }

    /// Says which files neither this device nor the bucket has, in one notice
    /// for all of them. Without any, the notice goes.
    public func noteMissingFiles(_ blobs: Set<ContentHash>) async throws {
        try await transaction(by: .engine) {
            try tables.dropNotices(.fileMissing)
            if blobs.isEmpty { return }
            var nodes: Set<NodeID> = []
            for blob in blobs.sorted() where nodes.count < 4 {
                for row in try db.rows(
                    "SELECT DISTINCT n FROM data WHERE hash = ? ORDER BY n LIMIT 4", [blob])
                {
                    nodes.insert(NodeID(row.text(0))!)
                }
            }
            let shown = nodes.sorted { $0.text < $1.text }.map { "@\($0.text)" }
            var place = ""
            if !shown.isEmpty {
                place = " (of \(shown.prefix(3).joined(separator: ", "))"
                    + "\(shown.count > 3 ? " and others" : ""))"
            }
            let files = blobs.count == 1 ? "a file" : "\(blobs.count) files"
            try tables.addNotice(
                .fileMissing,
                "this device doesn't have \(files) that changes name\(place), and the remote "
                    + "lacks \(blobs.count == 1 ? "it" : "them"). Running ge sync repair on the "
                    + "other devices brings back what one of them has (file-missing)")
        }
        announceChange()
    }
}

extension OperationVerdict {
    /// Why a change of this device may not be uploaded.
    fileprivate var problem: String? {
        switch self {
        case .valid: nil
        case .waits: "a newer program wrote it"
        case .invalid(_, _, let reason), .noID(let reason): reason
        }
    }
}
