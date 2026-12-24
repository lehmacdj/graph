import Darwin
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
    /// Its number.
    public var change: Int64
    /// It only waits for these blobs. Otherwise something is wrong with it.
    public var blobs: Set<ContentHash> = []
}

/// A segment that is in the bucket, with the numbers of its changes.
public struct SentSegment: Sendable {
    public var segment: LogSegment.Listed
    public var changes: [Int64]

    public init(segment: LogSegment.Listed, changes: [Int64]) {
        self.segment = segment
        self.changes = changes
    }
}

/// The changes that aren't sent.
public struct UnsentChanges: Sendable, Equatable {
    public var count: Int
    /// Of their bytes.
    public var size: Int64
    /// The number of the newest.
    public var newest: Int64
}

/// What the sync engine reads from the log to upload it
/// (docs/storage-sync-next/discovery-and-upload.md, Upload).
extension LogStore {
    /// The next segment of the changes that aren't sent, in the order of their
    /// numbers, and those among them that are kept back.
    ///
    /// - Parameter last: the number of the last change that was prepared
    ///   before, or 0.
    /// - Parameter newest: the number of the last change to take.
    /// - Parameter position: where the segment starts in this device's log.
    /// - Parameter skipped: changes that are left out without a word.
    /// - Parameter settled: the blobs that needn't be waited for. A change that
    ///   names any other is kept back. Nil if none need to.
    /// - Parameter file: where the plaintext goes if it is large. The caller
    ///   deletes it. If it can't be written, only that change is kept back.
    public func nextSegment(
        after last: Int64 = 0, through newest: Int64 = .max, at position: UInt64,
        skipping skipped: Set<Int64> = [], settled: Set<ContentHash>? = nil, file: URL
    ) throws -> (segment: PreparedSegment?, heldBack: [HeldBackChange]) {
        try read {
            var (last, heldBack) = (last, [HeldBackChange]())
            while true {
                let (segment, first, more) = try nextSegment(
                    after: last, through: newest, at: position, skipping: skipped,
                    settled: settled, file: file)
                heldBack += more
                if segment != nil || first == nil { return (segment, heldBack) }
                last = first!
            }
        }
    }

    /// - Returns: also the first change of the segment, which can be there
    ///   without the segment if the file can't be written.
    private func nextSegment(
        after last: Int64, through newest: Int64, at position: UInt64,
        skipping skipped: Set<Int64>, settled: Set<ContentHash>?, file: URL
    ) throws -> (segment: PreparedSegment?, first: Int64?, heldBack: [HeldBackChange]) {
        let own = try tables.deviceID()
        var changes: [(n: Int64, bytes: ByteSource)] = []
        var heldBack: [HeldBackChange] = []
        var blobs: Set<ContentHash> = []
        var size = 128  // more than any header
        var last = last
        while let row = try db.row(
            """
            SELECT n, length, device FROM change WHERE not_sent = 1 AND n > ? AND n <= ?
            ORDER BY n LIMIT 1
            """, [last, newest])
        {
            if skipped.contains(row.int(0)) {
                last = row.int(0)
                continue
            }
            // A damaged length must not overflow the sum.
            let length = min(max(0, Int(row.int(1))), LogSegment.maximumSize)
            size += LogSegment.operationHeader(length: length).count + length
            if !changes.isEmpty, size > LogSegment.writtenSize { break }
            last = row.int(0)
            let named: Set<ContentHash>
            let bytes: ByteSource
            do {
                (bytes, named) = try readForUpload(last, isOwn: row.blob(2) == own.bytes)
                if let settled, !named.isSubset(of: settled) {
                    throw HeldBackChange(
                        name: try tables.id(of: last).hex, reason: "its files come first",
                        change: last, blobs: named)
                }
            } catch let change as HeldBackChange {
                heldBack.append(change)
                size -= LogSegment.operationHeader(length: length).count + length
                continue
            }
            blobs.formUnion(named)
            changes.append((last, bytes))
        }
        guard !changes.isEmpty else { return (nil, nil, heldBack) }
        let (end, isTooFar) = position.addingReportingOverflow(UInt64(changes.count) - 1)
        guard !isTooFar, end <= UInt64(Int64.max) else { throw LogStoreError.positionsUsedUp }
        let positions = position...end
        let header = LogSegment.header(
            graph: try tables.graphID(), device: own, positions: positions,
            count: changes.count)
        let content: PreparedSegment.Content
        do {
            content = try self.content(header, changes.map(\.bytes), file)
        } catch let error as GraphStoreError {
            guard case .fileSystem(file.path, _) = error else { throw error }
            heldBack.append(HeldBackChange(
                name: try tables.id(of: changes[0].n).hex, reason: error.description,
                change: changes[0].n))
            return (nil, changes[0].n, heldBack)
        }
        return (
            PreparedSegment(
                device: own, positions: positions, content: content,
                changes: changes.map(\.n), blobs: blobs),
            changes[0].n, heldBack
        )
    }

    /// In memory, or in the file if a change is too large to share a segment.
    private func content(
        _ header: Data, _ changes: [ByteSource], _ file: URL
    ) throws -> PreparedSegment.Content {
        guard changes[0].count + 128 > LogSegment.writtenSize else {
            var content = header
            for bytes in changes {
                content.append(LogSegment.operationHeader(length: bytes.count))
                content.append(try bytes.read(0..<bytes.count))
            }
            return .data(content)
        }
        let output = try LocalFile(file.path, O_WRONLY | O_CREAT | O_TRUNC)
        try output.write(header)
        for bytes in changes {
            try output.write(LogSegment.operationHeader(length: bytes.count))
            for from in stride(from: 0, to: bytes.count, by: Self.batchSize) {
                try output.write(try bytes.read(from..<min(from + Self.batchSize, bytes.count)))
            }
        }
        return .file(file)
    }

    /// A change of the log, with the blobs that it refers to. Throws a
    /// `HeldBackChange` if it can't be uploaded.
    private func readForUpload(
        _ change: Int64, isOwn: Bool = false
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
            throw HeldBackChange(name: name, reason: error.description, change: change)
        }
        if isOwn, let reason = verdict.problem {
            throw HeldBackChange(name: verdict.id!.hex, reason: reason, change: change)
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

    /// How far `unsentChanges` counts.
    public static let mostUnsentCounted = 100_000

    /// The count goes up to `mostUnsentCounted`, and the size is that of the newest of them.
    public func unsentChanges() throws -> UnsentChanges {
        try read {
            let row = try db.row(
                """
                SELECT count(*), CAST(total(length) AS INTEGER), max(n) FROM
                  (SELECT n, length FROM change WHERE not_sent = 1 ORDER BY n DESC LIMIT \(Self.mostUnsentCounted))
                """)!
            return UnsentChanges(count: Int(row.int(0)), size: row.int(1), newest: row.int(2))
        }
    }

    /// The bytes of these changes together.
    public func size(of changes: Set<Int64>) throws -> Int64 {
        if changes.isEmpty { return 0 }
        let numbers = "[\(changes.map(String.init).joined(separator: ","))]"
        return try read {
            try db.row(
                """
                SELECT CAST(total(length) AS INTEGER) FROM change
                WHERE n IN (SELECT value FROM json_each(?))
                """, [numbers])!.int(0)
        }
    }

    public func changeID(_ change: Int64) throws -> ChangeID { try read { try tables.id(of: change) } }

    /// Many more would not fit into a status, which is at most 1 MiB. There is
    /// about one for each database that ever wrote, and one for each change that
    /// waits for an update.
    static let mostLastIDs = 50_000

    /// The last ids of this device's status: the changes from which every change
    /// leads back, through what each names as its previous one, that this device
    /// holds and the bucket has.
    /// - Parameter announced: changes that the status itself announces.
    /// - Parameter old: the ids in the status that it replaces. Those of changes
    ///   that this device lacks stay, so that a known loss isn't forgotten. They
    ///   come first if there are more ids than a status may have.
    public func lastIDs(
        announcing announced: [Int64] = [], keeping old: Set<ChangeID>
    ) throws -> Set<ChangeID> {
        try read {
            let lacking = try old.filter {
                try db.row("SELECT 1 FROM change WHERE id = ? AND state <> 0", [$0]) == nil
            }
            var ids = Set(lacking.sorted().prefix(Self.mostLastIDs))
            let numbers = "[\(announced.map(String.init).joined(separator: ","))]"
            let sent = """
                state <> 0 AND (not_sent = 0 OR n IN (SELECT value FROM json_each(?1)))
                """
            try db.forEach(
                """
                SELECT id FROM change WHERE \(sent) AND n NOT IN (
                  SELECT previous FROM change WHERE \(sent) AND previous IS NOT NULL)
                ORDER BY n DESC LIMIT \(Self.mostLastIDs - ids.count)
                """, [numbers]
            ) { row in
                if let id = ChangeID(bytes: row.blob(0)) { ids.insert(id) }
            }
            return ids
        }
    }

    /// Records in one transaction what a status that was written announces: the
    /// changes are sent, and their segments read.
    /// - Parameter count: that of the status before it. If the log was read up to
    ///   there, it is now read up to the new count.
    /// - Parameter missing: the blobs that neither this device nor the bucket has.
    public func recordSent(
        _ segments: [SentSegment], in status: DeviceRecord, after count: UInt64,
        missing: Set<ContentHash>
    ) async throws {
        try await transaction(by: .engine) {
            try write(status)
            for sent in segments {
                for change in sent.changes {
                    try db.run("UPDATE change SET not_sent = 0 WHERE n = ?", [change])
                }
                try tables.recordRead(
                    sent.segment, of: status.device, listing: [], changes: sent.changes)
            }
            try db.run(
                "UPDATE device SET read_to = ? WHERE device = ? AND read_to = ?",
                [status.count, status.device, count])
            try tables.setMissingFiles(try tables.missingFiles().union(missing))
        }
        announceChange()
    }

    /// The files that neither this device nor the bucket had when a change that
    /// names them was sent.
    public func missingFiles() throws -> Set<ContentHash> { try read { try tables.missingFiles() } }

    /// Records that the bucket has got some of them.
    public func removeMissingFiles(_ found: Set<ContentHash>) async throws {
        if try found.isEmpty || missingFiles().isDisjoint(with: found) { return }
        try await transaction(by: .engine) {
            try tables.setMissingFiles(try tables.missingFiles().subtracting(found))
        }
        announceChange()
    }
}

extension LogTables {
    func missingFiles() throws -> Set<ContentHash> {
        guard let text = try syncState(SyncStateKey.missingFiles)?.text,
            let hashes = try? JSONDecoder().decode([String].self, from: Data(text.utf8))
        else { return [] }
        return Set(hashes.compactMap(ContentHash.init(hex:)))
    }

    /// Also makes the notice, one for all files. Without any, it goes.
    func setMissingFiles(_ blobs: Set<ContentHash>) throws {
        if try missingFiles() == blobs { return }
        if blobs.isEmpty {
            try dropSyncState(SyncStateKey.missingFiles)
            return try dropNotices(.fileMissing)
        }
        let hashes = blobs.sorted().map { "\"\($0.hex)\"" }.joined(separator: ",")
        try setSyncState(SyncStateKey.missingFiles, "[\(hashes)]")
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
        try setNotices(.fileMissing, [
            "this device doesn't have \(files) that changes name\(place), and the remote lacks "
                + "\(blobs.count == 1 ? "it" : "them"). Running ge sync repair on the other "
                + "devices brings back what one of them has (file-missing)"
        ])
    }
}

extension OperationVerdict {
    /// Why a change of this device may not be uploaded.
    fileprivate var problem: String? {
        switch self {
        case .valid: nil
        case .waits: "a newer program wrote it. Update this program (upgrade-needed)"
        case .invalid(_, _, let reason), .noID(let reason):
            "this program takes it for invalid. Update the program: \(reason) (invalid-change)"
        }
    }
}
