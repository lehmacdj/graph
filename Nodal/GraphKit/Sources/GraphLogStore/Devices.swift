import Foundation
import GraphLog
import GraphStore

/// What the bucket says about a device, as its status was last read: a row of
/// `device`. Clients read names and retirements from there.
public struct DeviceRecord: Sendable, Equatable {
    public var device: DeviceID
    public var name: String
    public var program: String
    /// How many positions its status announces.
    public var count: UInt64
    /// The changes from which every change leads back that it holds and the
    /// bucket has.
    public var lastIDs: [ChangeID]
    /// When its status was written, by the store's clock, in milliseconds.
    public var seen: Int64
    /// When it was retired, in milliseconds, and by which device.
    public var retired: Retirement?

    public struct Retirement: Sendable, Equatable {
        public var wall: Int64
        public var by: DeviceID

        public init(wall: Int64, by: DeviceID) {
            self.wall = wall
            self.by = by
        }
    }

    public init(
        device: DeviceID, name: String, program: String, count: UInt64, lastIDs: [ChangeID],
        seen: Int64,
        retired: Retirement? = nil
    ) {
        self.device = device
        self.name = name
        self.program = program
        self.count = count
        self.lastIDs = lastIDs
        self.seen = seen
        self.retired = retired
    }
}

/// What the sync engine keeps in the database about other devices.
extension LogStore {
    /// Every device that the database knows from the bucket.
    public func devices() throws -> [DeviceRecord] {
        let rows = try read {
            try db.rows(
                """
                SELECT device, name, program, count, last_ids, seen_ms, retired_ms, retired_by
                FROM device ORDER BY device
                """)
        }
        return rows.map { row in
            DeviceRecord(
                device: DeviceID(uncheckedBytes: row.blob(0)), name: row.text(1),
                program: row.text(2), count: row.uint(3),
                lastIDs: LogTables.ids(row.blob(4)),
                seen: row.int(5),
                retired: row[6].int64.map {
                    .init(wall: $0, by: DeviceID(uncheckedBytes: row.blob(7)))
                })
        }
    }

    /// Records what a device's status says now. The retirement of this
    /// device's own id is final, whatever the bucket says later. If it says that a
    /// device is retired, a request to retire it is done. In any case, it is known now
    /// how a write of its retirement has ended.
    ///
    /// If the count fell, an older bucket was copied back or another database
    /// wrote the status, and the log is to be read again from its start.
    /// Otherwise new changes could take positions that were passed.
    public func record(_ status: DeviceRecord) async throws {
        try await transaction(by: .engine) { try write(status) }
        announceChange()
    }

    func write(_ status: DeviceRecord) throws {
        for id in status.lastIDs { _ = try tables.change(id) }
        let own = try tables.deviceID()
        let wasRetired = try tables.isRetired(status.device)
        if wasRetired, status.retired == nil, status.device != own {
            try tables.addNotice(
                .retirementLost,
                "the remote shows device \(status.device.hex) as live again, although it was "
                    + "retired; perhaps an old copy of the remote was copied back. Retire the "
                    + "device again if it is gone (retirement-lost)")
        }
        if try tables.syncState(SyncStateKey.retiring)?.text == status.device.hex {
            try tables.dropSyncState(SyncStateKey.retiring)
        }
        let keepsRetirement = wasRetired && status.retired == nil && status.device == own
        try db.run(
            """
            INSERT INTO device
              (device, name, program, count, last_ids, read_to, seen_ms, retired_ms, retired_by)
            VALUES (?, ?, ?, ?, ?, 0, ?, ?, ?)
            ON CONFLICT (device) DO UPDATE SET
              name = excluded.name, program = excluded.program, count = excluded.count,
              last_ids = excluded.last_ids, seen_ms = excluded.seen_ms,
              read_to = CASE WHEN excluded.count < read_to THEN 0 ELSE read_to END
              \(keepsRetirement
                ? "" : ", retired_ms = excluded.retired_ms, retired_by = excluded.retired_by")
              \(status.retired == nil
                ? "" : ", retire_requested_ms = NULL, retire_error = NULL")
            """,
            [
                status.device, status.name, status.program, status.count,
                LogTables.encoded(status.lastIDs), status.seen,
                status.retired.map { SQLValue.integer($0.wall) } ?? .null,
                status.retired.map { SQLValue.blob($0.by.bytes) } ?? .null,
            ])
        if status.device == own, !wasRetired, let retired = status.retired {
            // From now on it doesn't look at the bucket, which the user may delete.
            announceLongWrite()
            try blobs.markNoneAsInBucket()
            let missing = try missingChangesHeld()
            let word = shellQuoted(directory.path)
            let lacking = missing == 0 ? "" : ". The bucket also lacks "
                + (missing == 1 ? "1 change" : "\(missing) changes") + " that this device holds: after "
                + "\(shellCommand("ge sync rejoin", word)), run \(shellCommand("ge sync repair", word))"
            let date = Date(timeIntervalSince1970: Double(retired.wall) / 1_000)
                .formatted(date: .abbreviated, time: .omitted)
            try tables.addNotice(
                .retired,
                "this device was retired from the graph on \(date) from "
                    + "\(try tables.label(of: retired.by)); what wasn't sent is kept here "
                    + "until it rejoins\(lacking) (device-retired)")
            try setNotice(of: recordedMissingChanges())
        }
    }

    /// A log that has announced more than this device has read.
    public struct UnreadLog: Sendable {
        public var device: DeviceID
        public var readTo: UInt64
        public var count: UInt64
    }

    public func unreadLogs() throws -> [UnreadLog] {
        try read {
            try db.rows("SELECT device, read_to, count FROM device WHERE read_to < count").map {
                UnreadLog(
                    device: DeviceID(uncheckedBytes: $0.blob(0)), readTo: $0.uint(1),
                    count: $0.uint(2))
            }
        }
    }

    /// The retired devices whose logs have been read to the end.
    public func finishedDevices() throws -> Set<DeviceID> {
        Set(try read {
            try db.rows(
                "SELECT device FROM device WHERE retired_ms IS NOT NULL AND read_to = count"
            ).map { DeviceID(uncheckedBytes: $0.blob(0)) }
        })
    }
}

extension LogTables {
    static func encoded(_ ids: [ChangeID]) -> Data {
        CBOR.array(ids.map { .bytes($0.bytes) }).encoded()
    }

    static func ids(_ encoded: Data) -> [ChangeID] {
        (try? CBOR.decode(encoded))?.arrayValue?
            .compactMap { $0.bytesValue.flatMap(ChangeID.init(bytes:)) } ?? []
    }
}
