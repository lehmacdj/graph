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
                lastIDs: (try? CBOR.decode(row.blob(4)))?.arrayValue?
                    .compactMap { $0.bytesValue.flatMap(ChangeID.init(bytes:)) } ?? [],
                seen: row.int(5),
                retired: row[6].int64.map {
                    .init(wall: $0, by: DeviceID(uncheckedBytes: row.blob(7)))
                })
        }
    }

    /// Records what a device's status says now. The retirement of this
    /// device's own id is final, whatever the bucket says later.
    public func record(_ status: DeviceRecord) async throws {
        try await transaction(by: .engine) {
            for id in status.lastIDs { _ = try tables.change(id) }
            let own = try tables.deviceID()
            let wasRetired = try db.row(
                "SELECT retired_ms FROM device WHERE device = ?", [status.device])?[0].int64 != nil
            if wasRetired, status.retired == nil, status.device != own {
                try tables.addNotice(
                    .retirementLost,
                    "the remote shows device \(status.device.hex) as live again, although it was "
                        + "retired; perhaps an old copy of the remote was copied back. Retire the "
                        + "device again if it is gone (retirement-lost)")
            }
            let keepsRetirement = wasRetired && status.retired == nil && status.device == own
            try db.run(
                """
                INSERT INTO device
                  (device, name, program, count, last_ids, read_to, seen_ms, retired_ms, retired_by)
                VALUES (?, ?, ?, ?, ?, 0, ?, ?, ?)
                ON CONFLICT (device) DO UPDATE SET
                  name = excluded.name, program = excluded.program, count = excluded.count,
                  last_ids = excluded.last_ids, seen_ms = excluded.seen_ms
                  \(keepsRetirement
                    ? "" : ", retired_ms = excluded.retired_ms, retired_by = excluded.retired_by")
                """,
                [
                    status.device, status.name, status.program, status.count,
                    CBOR.array(status.lastIDs.map { .bytes($0.bytes) }).encoded(), status.seen,
                    status.retired.map { SQLValue.integer($0.wall) } ?? .null,
                    status.retired.map { SQLValue.blob($0.by.bytes) } ?? .null,
                ])
        }
        announceChange()
    }

    public func addNotice(_ kind: NoticeKind, _ text: String) async throws {
        try await transaction(by: .engine) { try tables.addNotice(kind, text) }
        announceChange()
    }
}
