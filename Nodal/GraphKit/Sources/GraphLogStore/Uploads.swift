import Darwin
import Foundation
import GraphEncryption
import GraphLog
import GraphStore
import os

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
    public var positions: ClosedRange<UInt64>
    public var tag: TagPrefix
    public var changes: [Int64]

    public init(positions: ClosedRange<UInt64>, tag: TagPrefix, changes: [Int64]) {
        self.positions = positions
        self.tag = tag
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
                let sizes: [ContentHash: UInt64]
                (bytes, sizes) = try readForUpload(last, isOwn: row.blob(2) == own.bytes)
                named = Set(sizes.keys)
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

    /// A change of the log, with the blobs that it refers to and their sizes. Throws a
    /// `HeldBackChange` if it can't be uploaded.
    func readForUpload(
        _ change: Int64, isOwn: Bool = false
    ) throws -> (ByteSource, [ContentHash: UInt64]) {
        var blobs: [ContentHash: UInt64] = [:]
        let (bytes, verdict): (ByteSource, OperationVerdict)
        do {
            (bytes, verdict) = try readChange(change) { _, action in
                if case .setData(_, .content(let hash, let size, inline: nil), _) = action {
                    blobs[hash] = size
                }
            }
        } catch let error as LogStoreError {
            guard case .damagedChange(let name) = error else { throw error }
            throw HeldBackChange(name: name, reason: error.description, change: change)
        }
        if isOwn, let reason = verdict.problem {
            throw HeldBackChange(name: verdict.id!.hex, reason: reason, change: change)
        }
        // In a format that this program doesn't know, the fields can mean something else.
        guard case .valid = verdict else { return (bytes, [:]) }
        return (bytes, blobs)
    }

    /// How far `unsentChanges` counts.
    public static let mostUnsentCounted = 100_000

    /// The count goes up to `mostUnsentCounted`, and the size is that of the newest of them.
    public func unsentChanges() throws -> UnsentChanges {
        // Not from what a transaction has written so far, which may not stay.
        if db.isInTransaction { return try countUnsentChanges() }
        return try read {
            // The engine asks after each file, and there can be very many changes.
            let version = [try db.row("PRAGMA data_version")!.int(0), transactions]
            if let unsent, unsent.version == version { return unsent.changes }
            let changes = try countUnsentChanges()
            unsent = (changes, version)
            return changes
        }
    }

    /// For a scan of the index `change_not_sent` that wants the numbers. Every number is in the
    /// range, but without it, SQLite can call a damaged length in the index a lack of memory (see
    /// `DamagedLog.idScans`).
    static let isNotSent = "not_sent = 1 AND n BETWEEN \(Int64.min) AND \(Int64.max)"

    private func countUnsentChanges() throws -> UnsentChanges {
        unsentCounts += 1
        let row = try db.row(
            """
            SELECT count(*), CAST(total(length) AS INTEGER), max(n) FROM
              (SELECT n, length FROM change WHERE \(Self.isNotSent)
               ORDER BY n DESC LIMIT \(Self.mostUnsentCounted))
            """)!
        return UnsentChanges(count: Int(row.int(0)), size: row.int(1), newest: row.int(2))
    }

    /// The changes that the table or its index `change_not_sent` says aren't sent. The two can
    /// differ: SQLite doesn't notice when it uses them, and its check doesn't tell if the index
    /// has more. Neither is always the right one, and it does no harm to send a change again. So
    /// one that either names counts as not sent, and also one whose mark is neither 0 nor 1.
    ///
    /// The subquery reads only the index, and the rest the whole table. The index is named, since
    /// with some statistics SQLite would read both from the table.
    func isUnsentAnywhere() throws -> String {
        guard try hasUnsentIndex() else { return "state <> 0 AND not_sent IS NOT 0" }
        return """
            state <> 0 AND (not_sent IS NOT 0
              OR n IN (SELECT n FROM change INDEXED BY change_not_sent WHERE \(Self.isNotSent)))
            """
    }

    /// False also if it is defined in another way.
    private func hasUnsentIndex() throws -> Bool {
        let actual = try db.row("SELECT sql FROM sqlite_schema WHERE name = 'change_not_sent'")?[0].text
        return actual?.split(whereSeparator: \.isWhitespace)
            == LogSchema.unsentIndex.split(whereSeparator: \.isWhitespace)
    }

    private static let logger = Logger(subsystem: "io.github.lehmacdj.graph", category: "log")

    /// How many aren't sent, for whoever could give up the graph's directory by the answer. This
    /// reads the whole table.
    public func exactUnsentCount() throws -> Int {
        try read {
            Int(try db.row(
                "SELECT count(*) FROM change NOT INDEXED WHERE \(isUnsentAnywhere())")!.int(0))
        }
    }

    /// Marks in the table and the index what either says isn't sent. Without this, the engine
    /// never sends what the index lacks.
    ///
    /// This reads the whole table, so it is only for each complete listing, which a repair
    /// begins with too, and for a request to retire this device.
    ///
    /// It also makes the index again if it is missing or another one has its name. A rebuild
    /// refuses a graph with any other such damage. But it names `ge sync repair` as what saves the
    /// changes, and that must always have a way to run.
    public func mendUnsentMarks() async throws {
        do {
            try await checkAndMendUnsentMarks()
        } catch let error where !(error is CancellationError) {
            throw LogStoreError.unsentMarksNotMended(reason: describe(error))
        }
    }

    private func checkAndMendUnsentMarks() async throws {
        unsentMarkChecks += 1
        let (hasIndex, isRight) = try read {
            guard try hasUnsentIndex() else { return (false, false) }
            let isRight = try db.row(
                """
                WITH listed AS MATERIALIZED (
                  SELECT n FROM change INDEXED BY change_not_sent WHERE \(Self.isNotSent))
                SELECT count(*) = total(state <> 0 AND n IN listed) AND count(*) = (SELECT count(*) FROM listed)
                FROM change NOT INDEXED WHERE not_sent IS NOT 0
                """)!.int(0) == 1
            return (true, isRight)
        }
        if isRight { return }
        try await transaction(by: .request) {
            announceLongWrite()
            if try !hasUnsentIndex() {
                try db.run("DROP INDEX IF EXISTS change_not_sent")
                try db.run(LogSchema.unsentIndex)
            }
            // The table first, since the index is then made from it. This device doesn't hold the
            // changes in state 0, and a mark of one would block the upload.
            try db.run("UPDATE change SET not_sent = 0 WHERE state = 0 AND not_sent IS NOT 0")
            try db.run(
                "UPDATE change SET not_sent = 1 WHERE not_sent IS NOT 1 AND \(isUnsentAnywhere())")
            try db.run("REINDEX change_not_sent")
        }
        Self.logger.notice(
            "mended the marks of unsent changes; the index was \(hasIndex ? "there" : "missing", privacy: .public)")
        announceChange()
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
                    sent.positions, sent.tag, of: status.device, changes: sent.changes)
            }
            try db.run(
                "UPDATE device SET read_to = ? WHERE device = ? AND read_to = ?",
                [status.count, status.device, count])
            try tables.setMissingFiles(try tables.missingFiles().union(missing))
        }
        announceChange()
    }

    /// The files that neither this device nor the bucket had when a change that
    /// names them was sent, or when they were wanted.
    public func missingFiles() throws -> Set<ContentHash> { try read { try tables.missingFiles() } }

    /// Those among them that are here again, or that can't be read. The engine uploads
    /// them after its next discovery.
    public func returnedFiles() throws -> Set<ContentHash> {
        try missingFiles().filter { (try? blobs.isIntact($0)) ?? true }
    }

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
        let place = try nodes(with: blobs)
        let files = blobs.count == 1 ? "a file" : "\(blobs.count) files"
        try setNotices(.fileMissing, [
            "this device has no intact copy of \(files) that changes name\(place), and the remote lacks "
                + "\(blobs.count == 1 ? "it" : "them"). Running ge sync repair on the other "
                + "devices brings back what one of them has (file-missing)"
        ])
    }
}

extension LogTables {
    /// The first nodes that have these files, such as " (of @a, @b)". Empty if only
    /// older versions have them.
    func nodes(with blobs: Set<ContentHash>) throws -> String {
        var nodes: Set<NodeID> = []
        for blob in blobs.sorted() where nodes.count < 4 {
            for row in try db.rows(
                "SELECT DISTINCT n FROM data WHERE hash = ? ORDER BY n LIMIT 4", [blob])
            {
                nodes.insert(try row.node(0))
            }
        }
        let shown = nodes.sorted { $0.text < $1.text }.map { "@\($0.text)" }
        if shown.isEmpty { return "" }
        return " (of \(shown.prefix(3).joined(separator: ", "))"
            + "\(shown.count > 3 ? " and others" : ""))"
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
