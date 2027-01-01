import Foundation
import GraphEncryption
import GraphLog
import GraphStore

/// What a person is shown of a graph's syncing, beside `SyncState`, by what the
/// database holds (docs/storage-sync-next/commands-and-configuration.md, status).
public struct SyncStatus: Sendable, Equatable {
    /// How many changes aren't sent, up to `LogStore.mostUnsentCounted`.
    public var unsent = 0
    /// How many of them name a file, which is sent before the change. It may be one of a
    /// version that isn't current any more.
    public var unsentWithFiles = 0
    /// Files that this device and the bucket lacked, and that are here again. No change is
    /// marked as not sent for them.
    public var returnedFiles = 0
    /// Until it has ended, the bucket can lack changes and files that nothing else counts.
    public var repair: RepairStage?
    /// Whether this device knows of nothing that the bucket lacks and it holds.
    public var isEverythingSent: Bool {
        unsent == 0 && returnedFiles == 0 && repair == nil && missing.held == 0 && !hasLost
    }
    /// Whether the log has lost changes, of which nothing says whether they were sent.
    public var hasLost = false
    /// How many received changes aren't applied yet, for lack of space or since their bytes are
    /// damaged, as the errors say, or since that goes on now.
    public var pending = 0
    public var waitingForUpdate = 0
    public var invalid = 0
    /// What the last complete listing showed as missing in the bucket.
    public var missing = MissingChanges()
    /// How many segments of the bucket this device has read.
    public var segmentsRead = 0
    public var isLongWriteRunning = false
    /// How many changes the log holds, and their bytes.
    public var changes = 0
    public var logSize: Int64 = 0
    /// How far this device's clock is ahead of the object storage's, in milliseconds.
    /// Nil if it isn't known.
    public var clockOffset: Int64?
    /// Whether edits made here show a wrong time, by the `clockOffset`.
    public static func isClockWrong(by offset: Int64) -> Bool {
        offset.magnitude > HLC.maxDrift.magnitude / 2
    }
    /// This device first, then the others, and those that are retired last.
    public var devices: [Device] = []

    public struct Device: Sendable, Equatable {
        public var record: DeviceRecord
        public var label: String
        public var isOwn: Bool
        /// Whether it lacks a change that this device knows to be in the bucket. Only
        /// said if this device holds all that the last ids of its status name, since it
        /// may be ahead otherwise. It may lack an earlier one that its status can't show,
        /// so nothing says that it doesn't. Nor is it found out for a retired one.
        public var isBehind: Bool
        /// The label of the device that retired it.
        public var retiredBy: String?
    }
}

/// See `LogStore.statusVersion`.
public struct StatusVersion: Sendable, Equatable {
    fileprivate var numbers: [Int64?]
    fileprivate var values: [[String]]
    fileprivate var devices: [DeviceRecord]
}

extension LogStore {
    public func clockOffset() throws -> Int64? {
        try read { try tables.syncState(SyncStateKey.clockOffset)?.int64 }
    }

    /// See `SyncStatus.hasLost`.
    public func hasLostChanges() throws -> Bool { try read { try tables.lacksNumbers() } }

    /// The same, cheap enough to ask after every change, but it doesn't find every loss.
    public func showsLostChanges() throws -> Bool { try read { try tables.showsLostNumbers() } }

    private func invalidChanges() throws -> Int {
        try read {
            Int(try db.row(
                "SELECT count(*) FROM change WHERE state = ?", [ChangeState.invalid.rawValue])!.int(0))
        }
    }

    /// `missingChangesHeld`, and how many changes are invalid if a notice is about one. Both read much of the log
    /// if there are many, so they are counted anew only if the `statusVersion` differs.
    public func rareCounts() throws -> (missing: Int, invalid: Int) {
        let hasInvalid = try !read { try tables.notices(.invalidChange) }.isEmpty
        if !hasInvalid, try read({ try tables.ranges(SyncStateKey.missingChanges) }).isEmpty { return (0, 0) }
        let version = try statusVersion()
        if let last = lastRareCounts, last.version == version { return last.counts }
        let counts = (try missingChangesHeld(), hasInvalid ? try invalidChanges() : 0)
        lastRareCounts = (version, counts)
        return counts
    }

    public func syncStatus() throws -> SyncStatus {
        let devices = try devices()
        let own = try deviceID()
        let ownIDs = devices.first { $0.device == own }?.lastIDs ?? []
        let expected = try lastIDs(keeping: Set(ownIDs))
        return try read {
            func count(_ sql: String, with values: [any SQLBindable] = []) throws -> Int {
                Int(try db.row("SELECT count(*) FROM \(sql)", values)!.int(0))
            }
            func count(_ state: ChangeState) throws -> Int {
                try count("change WHERE state = ?", with: [state.rawValue])
            }
            let log = try db.row(
                """
                SELECT count(*), CAST(total(length) AS INTEGER),
                  CAST(total(\(isUnsentAnywhere())) AS INTEGER)
                FROM change NOT INDEXED WHERE state <> 0
                """)!
            let rows = try devices.map { record in
                SyncStatus.Device(
                    record: record, label: try tables.label(of: record.device),
                    isOwn: record.device == own,
                    isBehind: try record.retired == nil && holds(record.lastIDs)
                        && !leads(from: Set(record.lastIDs), to: expected),
                    retiredBy: try record.retired.map { try tables.label(of: $0.by) })
            }
            return SyncStatus(
                unsent: min(Int(log.int(2)), Self.mostUnsentCounted),
                unsentWithFiles: try unsentWithFiles(),
                returnedFiles: try returnedFiles().count, repair: try tables.repairStage(),
                hasLost: try tables.lacksNumbers(),
                pending: try count("change WHERE state = 1 AND state IN (1, 2)"),
                waitingForUpdate: try count("change WHERE state = 2 AND state IN (1, 2)"),
                invalid: try count(.invalid), missing: try recordedMissingChanges(),
                segmentsRead: try count("main.segment"),
                isLongWriteRunning: Announcement.isMade(.longWrite, in: directory),
                changes: Int(log.int(0)), logSize: log.int(1),
                clockOffset: try tables.syncState(SyncStateKey.clockOffset)?.int64,
                devices: rows.sorted {
                    func rank(_ device: SyncStatus.Device) -> Int {
                        device.record.retired != nil ? 2 : device.isOwn ? 0 : 1
                    }
                    return (rank($0), -$0.record.seen) < (rank($1), -$1.record.seen)
                })
        }
    }

    /// Differs whenever `syncStatus` can say something else, except by a clock or by files. This
    /// reads only little, so that whoever shows the status needn't read it for each sign of the
    /// engine's progress.
    public func statusVersion() throws -> StatusVersion {
        let ofProgress = [
            SyncStateKey.lastLook, SyncStateKey.lookRequested, SyncStateKey.lookOfPerson,
            SyncStateKey.lookAnswer, SyncStateKey.activity, SyncStateKey.uploadProgress,
            SyncStateKey.failingUntil,
        ]
        let devices = try devices()
        return try read {
            StatusVersion(
                numbers: try [
                    "SELECT max(n) FROM change", "SELECT max(n) FROM segment",
                    "SELECT count(*) FROM change WHERE not_sent = 1",
                    "SELECT count(*) FROM change WHERE state = 1 AND state IN (1, 2)",
                    "SELECT count(*) FROM change WHERE state = 2 AND state IN (1, 2)",
                ].map { try db.row($0)![0].int64 },
                values: try db.rows(
                    """
                    SELECT key, quote(value) FROM meta
                    UNION ALL SELECT key, quote(value) FROM sync_state
                      WHERE key NOT IN (SELECT value FROM json_each(?))
                    """, ["[\(ofProgress.map { "\"\($0)\"" }.joined(separator: ","))]"]
                ).map { [$0.text(0), $0.text(1)] },
                devices: devices)
        }
    }

    /// The tables know only the files of current versions, so the log says the rest.
    private func unsentWithFiles() throws -> Int {
        try db.rows(
            """
            SELECT n, EXISTS (
              SELECT 1 FROM data WHERE change = change.n AND hash IS NOT NULL AND inline IS NULL)
            FROM change WHERE \(Self.isNotSent) ORDER BY n DESC LIMIT \(Self.mostUnsentCounted)
            """
        ).count { row in
            if row.int(1) == 1 { return true }
            do {
                return try !readForUpload(row.int(0)).1.isEmpty
            } catch is HeldBackChange {
                return false
            }
        }
    }

    /// Whether this device holds all of these changes.
    private func holds(_ ids: [ChangeID]) throws -> Bool {
        try ids.allSatisfy {
            try db.row("SELECT 1 FROM change WHERE id = ? AND state <> 0", [$0]) != nil
        }
    }

    /// Whether following the previous ids from the last ids of a device's status gets
    /// to all of these, or can't tell since it gets to a change whose previous one isn't known
    /// here.
    private func leads(from ids: Set<ChangeID>, to expected: Set<ChangeID>) throws -> Bool {
        func numbers(_ ids: Set<ChangeID>) throws -> [Int64] {
            try ids.compactMap { try db.row("SELECT n FROM change WHERE id = ?", [$0])?.int(0) }
        }
        var left = Set(try numbers(expected.subtracting(ids)))
        if left.isEmpty { return true }
        var isUnclear = false
        let starts = try numbers(ids).map(String.init).joined(separator: ",")
        try db.forEach(
            """
            WITH RECURSIVE known (n) AS (
              SELECT value FROM json_each(?)
              UNION SELECT previous FROM change JOIN known USING (n) WHERE previous IS NOT NULL)
            SELECT n, state IN (0, 1, 2) FROM known JOIN change USING (n)
            """, ["[\(starts)]"]
        ) {
            left.remove($0.int(0))
            if $0.int(1) == 1 { isUnclear = true }
        }
        return isUnclear || left.isEmpty
    }

    /// Dismisses every notice. Changes that were missing in the bucket until now get no
    /// notice again.
    /// - Returns: how many notices there were.
    public func dismissNotices() async throws -> Int {
        let count = try await transaction(by: .request) {
            let count = try tables.notices().count
            try tables.dropSyncState(SyncStateKey.notices)
            let missing = try tables.ranges(SyncStateKey.missingChanges)
            if !missing.isEmpty { try tables.setRanges(SyncStateKey.missingDismissed, missing) }
            return count
        }
        announceChange()
        return count
    }

    /// Records how far this device's clock is ahead of the object storage's, whose times
    /// have no more than whole seconds. So it leaves small differences alone.
    public func recordClockOffset(_ offset: Int64) async throws {
        let old = try read { try tables.syncState(SyncStateKey.clockOffset)?.int64 }
        if let old, SyncStatus.isClockWrong(by: old) == SyncStatus.isClockWrong(by: offset) {
            let (change, isTooLarge) = old.subtractingReportingOverflow(offset)
            if !isTooLarge, change.magnitude < 5_000 { return }
        }
        try await transaction(by: .engine) {
            try tables.setSyncState(SyncStateKey.clockOffset, offset)
        }
        announceChange()
    }
}
