import Foundation
import GraphLog
import GraphStore

/// What the bucket says about a device, as its status was last read: a row of
/// `device`. Clients read names, heads and retirements from there.
public struct DeviceRecord: Sendable, Equatable {
    public var device: DeviceID
    public var name: String
    public var program: String
    /// The seq through which its operations are announced.
    public var head: UInt64
    /// Its version vector, as encoded in the status.
    public var vector: Data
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
        device: DeviceID, name: String, program: String, head: UInt64, vector: Data, seen: Int64,
        retired: Retirement? = nil
    ) {
        self.device = device
        self.name = name
        self.program = program
        self.head = head
        self.vector = vector
        self.seen = seen
        self.retired = retired
    }
}

/// What the sync engine keeps in the database about other devices.
extension LogStore {
    /// Every device that the database knows from the bucket.
    public func devices() throws -> [DeviceRecord] {
        try db.rows(
            """
            SELECT device, name, program, head, vector, seen_ms, retired_ms, retired_by
            FROM device ORDER BY device
            """
        ).map { row in
            DeviceRecord(
                device: DeviceID(uncheckedBytes: row.blob(0)), name: row.text(1),
                program: row.text(2), head: row.uint(3), vector: row.blob(4), seen: row.int(5),
                retired: row[6].int64.map {
                    .init(wall: $0, by: DeviceID(uncheckedBytes: row.blob(7)))
                })
        }
    }

    /// Records what a device's status says now. The retirement of this
    /// device's own id is final, whatever the bucket says later.
    public func record(_ status: DeviceRecord) async throws {
        try await transaction {
            let own = try tables.deviceID()
            let wasRetired = try db.row(
                "SELECT retired_ms FROM device WHERE device = ?", [status.device])?[0].int64 != nil
            if wasRetired, status.retired == nil, status.device != own {
                try tables.addNotice(
                    .retirementLost,
                    "the remote shows device \(status.device.hex) as live again, although it was "
                        + "retired; perhaps an old backup of the remote was copied back. Run "
                        + "ge sync restore, or retire the device again")
            }
            let keepsRetirement = wasRetired && status.retired == nil && status.device == own
            try db.run(
                """
                INSERT INTO device
                  (device, name, program, head, vector, seen_ms, retired_ms, retired_by)
                VALUES (?, ?, ?, ?, ?, ?, ?, ?)
                ON CONFLICT (device) DO UPDATE SET
                  name = excluded.name, program = excluded.program, head = excluded.head,
                  vector = excluded.vector, seen_ms = excluded.seen_ms
                  \(keepsRetirement
                    ? "" : ", retired_ms = excluded.retired_ms, retired_by = excluded.retired_by")
                """,
                [
                    status.device, status.name, status.program, status.head, status.vector,
                    status.seen,
                    status.retired.map { SQLValue.integer($0.wall) } ?? .null,
                    status.retired.map { SQLValue.blob($0.by.bytes) } ?? .null,
                ])
        }
        announceChange()
    }

    /// The last seq of the device that was applied, 0 if none was.
    public func appliedSeq(of device: DeviceID) throws -> UInt64 { try tables.appliedSeq(device) }

    /// Whether every operation of the device in the range was applied or is
    /// stored.
    public func holds(_ seqs: ClosedRange<UInt64>, of device: DeviceID) throws -> Bool {
        try db.readTransaction {
            let first = max(seqs.lowerBound, try tables.appliedSeq(device) + 1)
            guard first <= seqs.upperBound else { return true }
            let stored = try db.row(
                """
                SELECT count(*) FROM (
                  SELECT seq FROM deferred WHERE device = ?1 AND seq BETWEEN ?2 AND ?3
                  UNION SELECT seq FROM op WHERE device = ?1 AND seq BETWEEN ?2 AND ?3)
                """, [device, first, seqs.upperBound])!.uint(0)
            return stored == seqs.upperBound - first + 1
        }
    }

    /// If the operation after `seq` isn't stored: the last seq before the next
    /// stored one, or `.max` if there is none.
    public func gap(after seq: UInt64, of device: DeviceID) throws -> UInt64? {
        let next = try db.row(
            "SELECT min(seq) FROM deferred WHERE device = ? AND seq > ?", [device, seq])?[0].uint64
        guard let next else { return .max }
        return next == seq + 1 ? nil : next - 1
    }

    /// Forgets the waiting operations of the device from `seq` on, because the
    /// bucket holds two different ones there. They must not apply when what
    /// they wait for arrives.
    public func dropWaitingChanges(from seq: UInt64, of device: DeviceID) async throws {
        try await transaction {
            for table in ["deferred", "deferred_chunk"] {
                try db.run(
                    "DELETE FROM \(table) WHERE device = ? AND seq >= ?", [device, seq])
            }
        }
    }

    public func addNotice(_ kind: NoticeKind, _ text: String) async throws {
        try await transaction { try tables.addNotice(kind, text) }
        announceChange()
    }
}
