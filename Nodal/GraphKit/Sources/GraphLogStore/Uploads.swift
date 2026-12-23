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
    public var seqs: ClosedRange<UInt64>
    public var content: Content
    /// The blobs that its operations refer to, which come first.
    public var blobs: Set<ContentHash>
}

/// What the sync engine reads from the log to upload it
/// (docs/storage-sync-next/discovery-and-upload.md, Upload).
extension LogStore {
    /// Records a cut after everything that this device has written, and makes
    /// all of it durable, so that it may be uploaded.
    @discardableResult
    public func recordCut() async throws -> UInt64 {
        try await transaction(isOwnChange: true) {
            let last = try tables.nextSeq() - 1
            try tables.setSyncState(SyncStateKey.cutSeq, last)
            return last
        }
    }

    public enum NextSegment: Sendable {
        case segment(PreparedSegment)
        /// The operation is malformed, so neither it nor any after it may be
        /// uploaded.
        case malformed(seq: UInt64, reason: String)
        /// This database doesn't hold the operation.
        case missing(seq: UInt64)
    }

    /// The next segment of a device's operations.
    ///
    /// - Parameter isHistory: whether they are already part of the log
    ///   elsewhere, or were announced. They are then cut like merged segments,
    ///   where that is possible.
    /// - Parameter file: where the plaintext goes if it is large. The caller
    ///   deletes it.
    public func nextSegment(
        of device: DeviceID, from start: UInt64, through end: UInt64, isHistory: Bool = false,
        file: URL
    ) throws -> NextSegment {
        try db.readTransaction {
            // A block that is larger than the most that is read here is made of
            // operations of less than one byte.
            let sizes = try db.rows(
                """
                SELECT seq, length FROM op WHERE device = ? AND seq BETWEEN ? AND ?
                ORDER BY seq LIMIT 65536
                """, [device, start, end]
            ).map { (seq: $0.uint(0), length: Int($0.int(1))) }
            guard sizes.first?.seq == start else { return .missing(seq: start) }
            var plainSizes: [Int] = []  // of the first 1, 2, ... operations
            var total = 64  // more than any header
            for (index, size) in sizes.enumerated() {
                guard size.seq == start + UInt64(index) else { break }
                total += LogSegment.operationHeader(length: size.length).count + size.length
                if index > 0, total > LogSegment.writtenSize { break }
                plainSizes.append(total)
            }
            let count = Self.segmentCount(
                from: start, available: plainSizes.count, isHistory: isHistory)
            return try prepare(device, start, count, isLarge: plainSizes[0] > LogSegment.writtenSize, file)
        }
    }

    /// How many of the next operations, of which this many fit, make one
    /// segment. It never holds both seq 16n and seq 16n + 1, unless it is a
    /// whole block of a compactor's.
    static func segmentCount(from start: UInt64, available: Int, isHistory: Bool) -> Int {
        var count = min(available, 16 - Int((start - 1) % 16))
        var block = 256
        while isHistory, block <= available, (start - 1) % UInt64(block) == 0 {
            count = block
            block *= 16
        }
        return count
    }

    private func prepare(
        _ device: DeviceID, _ start: UInt64, _ count: Int, isLarge: Bool, _ file: URL
    ) throws -> NextSegment {
        var blobs: Set<ContentHash> = []
        var operations: [ByteSource] = []
        for seq in start..<(start + UInt64(count)) {
            let id = OperationID(device: device, seq: seq)
            guard let bytes = try tables.operation(id, in: .op) else { return .missing(seq: seq) }
            let (named, reason) = try Self.checkOwn(bytes, id)
            if let reason {
                if operations.isEmpty { return .malformed(seq: seq, reason: reason) }
                break  // what comes before it can go
            }
            blobs.formUnion(named)
            operations.append(bytes)
        }
        let seqs = start...(start + UInt64(operations.count) - 1)
        let header = LogSegment.header(graph: try tables.graphID(), device: device, seqs: seqs)
        guard isLarge else {
            var content = header
            for operation in operations {
                content.append(LogSegment.operationHeader(length: operation.count))
                content.append(try operation.read(0..<operation.count))
            }
            return .segment(PreparedSegment(
                device: device, seqs: seqs, content: .data(content), blobs: blobs))
        }
        guard FileManager.default.createFile(atPath: file.path, contents: header) else {
            throw GraphStoreError.fileSystem(path: file.path, errno: errno)
        }
        let handle = try FileHandle(forWritingTo: file)
        defer { try? handle.close() }
        try handle.seekToEnd()
        try handle.write(contentsOf: LogSegment.operationHeader(length: operations[0].count))
        for from in stride(from: 0, to: operations[0].count, by: Self.batchSize) {
            let to = min(from + Self.batchSize, operations[0].count)
            try handle.write(contentsOf: try operations[0].read(from..<to))
        }
        return .segment(PreparedSegment(
            device: device, seqs: seqs, content: .file(file), blobs: blobs))
    }

    /// The blobs that an operation refers to, and why it may not be uploaded, if
    /// it is malformed.
    private static func checkOwn(
        _ bytes: ByteSource, _ id: OperationID
    ) throws -> (blobs: [ContentHash], reason: String?) {
        var named: [ContentHash] = []
        let verdict = try LogOperation.read(bytes) { _, action in
            if case .setData(_, .content(let hash, _, inline: nil), _) = action {
                named.append(hash)
            }
        }
        switch verdict {
        case .valid(let header):
            return (named, header.id == id ? nil : "it has another change's id")
        case .waits: return (named, "a newer program wrote it")
        case .invalid(_, let why), .noIdentity(let why): return (named, why)
        }
    }

    // MARK: Changes that wait under an earlier id

    /// The changes that wait under an earlier id of this device, or nil if none
    /// do. The database holds all of them.
    public func waitingChanges(of device: DeviceID) throws -> ClosedRange<UInt64>? {
        try db.readTransaction { try tables.waitingChanges(of: device) }
    }

    /// The seqs in the range whose operations the log holds.
    public func heldSeqs(
        _ seqs: ClosedRange<UInt64>, of device: DeviceID
    ) throws -> [ClosedRange<UInt64>] {
        try db.rows(
            """
            SELECT min(seq), max(seq) FROM (
              SELECT seq, seq - row_number() OVER (ORDER BY seq) AS run
              FROM op WHERE device = ? AND seq BETWEEN ? AND ?)
            GROUP BY run ORDER BY 1
            """, [device, seqs.lowerBound, seqs.upperBound]
        ).map { $0.uint(0)...$0.uint(1) }
    }

    /// The blobs that these operations refer to.
    public func blobs(
        namedBy seqs: ClosedRange<UInt64>, of device: DeviceID
    ) throws -> Set<ContentHash> {
        var blobs: Set<ContentHash> = []
        for seq in seqs {
            let id = OperationID(device: device, seq: seq)
            guard let bytes = try tables.operation(id, in: .op) else { continue }
            blobs.formUnion(try Self.checkOwn(bytes, id).blobs)
        }
        return blobs
    }

    /// Records that the changes that waited under an earlier id are announced
    /// there through `seq`.
    public func recordSent(_ seq: UInt64, of device: DeviceID) async throws {
        try await transaction {
            var waiting = try tables.deviceSeqs(SyncStateKey.waitingIDs)
            guard waiting[device] == seq else { return }
            waiting[device] = nil
            try tables.setDeviceSeqs(SyncStateKey.waitingIDs, waiting)
            var former = try tables.deviceSeqs(SyncStateKey.formerIDs)
            former[device] = max(former[device] ?? 0, seq)
            try tables.setDeviceSeqs(SyncStateKey.formerIDs, former)
            if try !tables.keepsFullLog() {
                try tables.forgetOperations(of: device, through: seq)
            }
        }
    }

    /// Whether the log holds every operation of the device in the range.
    public func logHolds(_ seqs: ClosedRange<UInt64>, of device: DeviceID) throws -> Bool {
        try db.row(
            "SELECT count(*) FROM op WHERE device = ? AND seq BETWEEN ? AND ?",
            [device, seqs.lowerBound, seqs.upperBound])!.uint(0) == UInt64(seqs.count)
    }

    /// Drops the notices of a kind that describes a state, once that is over.
    public func dropNotices(_ kind: NoticeKind, starting text: String = "") async throws {
        let prefix = kind.rawValue + ": " + text
        guard try tables.notices().contains(where: { $0.hasPrefix(prefix) }) else { return }
        try await transaction {
            let rest = try tables.notices().filter { !$0.hasPrefix(prefix) }
            try tables.setSyncState(SyncStateKey.notices, rest.joined(separator: "\n"))
        }
        announceChange()
    }
}

extension LogTables {
    func waitingChanges(of device: DeviceID) throws -> ClosedRange<UInt64>? {
        guard let last = try deviceSeqs(SyncStateKey.waitingIDs)[device] else { return nil }
        let announced = try deviceSeqs(SyncStateKey.formerIDs)[device] ?? 0
        guard let first = try db.row(
            "SELECT min(seq) FROM op WHERE device = ? AND seq > ?", [device, announced])?[0].uint64,
            first <= last
        else { return nil }
        return first...last
    }

    /// Deletes announced operations that the tables hold, on a device that
    /// doesn't keep the full log.
    func forgetOperations(of device: DeviceID, through seq: UInt64) throws {
        let last = min(seq, try appliedSeq(device))
        for table in ["op", "op_chunk"] {
            try db.run("DELETE FROM \(table) WHERE device = ? AND seq <= ?", [device, last])
        }
    }
}
