import Foundation
import GraphLog
import GraphStore

/// How far a database has written and announced its own changes.
public struct OwnHistory: Sendable, Equatable {
    public var device: DeviceID
    /// The last seq that it has announced, as far as it knows.
    public var announced: UInt64
    /// The last seq that it has written.
    public var last: UInt64
    /// The last seq of the latest cut.
    public var cut: UInt64
    /// The name of the segment that it uploaded and that ends at `announced`,
    /// with its ETag.
    public var segment: String?
    public var segmentETag: String?
    public var keepsFullLog: Bool
    /// Whether it has read its own status as retired, which is final.
    public var isRetired: Bool
}

extension LogStore {
    public func ownHistory() throws -> OwnHistory {
        try db.readTransaction {
            let device = try tables.deviceID()
            return OwnHistory(
                device: device, announced: try tables.uploadedSeq(),
                last: try tables.nextSeq() - 1,
                cut: try tables.syncState(SyncStateKey.cutSeq)?.uint64 ?? 0,
                segment: try tables.syncState(SyncStateKey.uploadedKey)?.text,
                segmentETag: try tables.syncState(SyncStateKey.uploadedETag)?.text,
                keepsFullLog: try tables.keepsFullLog(),
                isRetired: try db.row(
                    "SELECT retired_ms FROM device WHERE device = ?", [device])?[0].int64 != nil)
        }
    }

    /// Earlier ids of this device under which changes wait to be announced,
    /// each with the last seq of those.
    public func waitingIDs() throws -> [DeviceID: UInt64] {
        try tables.deviceSeqs(SyncStateKey.waitingIDs)
    }

    public enum OwnComparison: Sendable, Equatable {
        /// It holds only operations that this database has, or had and
        /// announced.
        case same
        /// The first operation that differs has a seq that this database has
        /// announced, so the bucket holds two histories.
        case twoHistories(UInt64)
        /// Another database wrote the operation with this seq under the same
        /// device id, so this one is a copy. `announced` is the first seq that
        /// differs and that this database has announced, if one does.
        case foreign(UInt64, announced: UInt64?)
    }

    /// Compares a valid segment of this device's own id with its log.
    public func compareOwn(
        _ segment: sending ByteSource, of device: DeviceID, seqs: ClosedRange<UInt64>
    ) throws -> OwnComparison {
        try db.readTransaction {
            try checkIdentity(device)
            let announced = try tables.uploadedSeq()
            var differing: UInt64?
            var foreign: UInt64?
            _ = try LogSegment.read(
                segment, graph: try tables.graphID(), device: device, seqs: seqs
            ) { verdict, bytes in
                guard foreign == nil, let id = verdict.id else { return }
                let own = try tables.operation(id, in: .op)
                if let own, try own.isEqual(to: bytes) { return }
                if id.seq > announced {
                    foreign = id.seq
                } else if own != nil, differing == nil {
                    differing = id.seq
                }
            }
            if let foreign { return .foreign(foreign, announced: differing) }
            return differing.map(OwnComparison.twoHistories) ?? .same
        }
    }

    /// Records that a status announced the operations through `seq`, and the
    /// segment that ends there, if one does. A device that doesn't keep the
    /// full log then forgets those that its tables hold.
    public func recordAnnounced(
        _ seq: UInt64, of device: DeviceID, segment: (name: String, etag: String)?
    ) async throws {
        try await transaction {
            try checkIdentity(device)
            guard seq >= (try tables.uploadedSeq()), seq < (try tables.nextSeq()) else {
                preconditionFailure("announced \(seq), which is not an own pending seq")
            }
            try tables.setSyncState(SyncStateKey.uploadedSeq, seq)
            for (key, value) in [
                (SyncStateKey.uploadedKey, segment?.name),
                (SyncStateKey.uploadedETag, segment?.etag),
            ] {
                if let value {
                    try tables.setSyncState(key, value)
                } else {
                    try db.run("DELETE FROM sync_state WHERE key = ?", [key])
                }
            }
            if try !tables.keepsFullLog() {
                let last = min(seq, try tables.appliedSeq(device))
                for table in ["op", "op_chunk"] {
                    try db.run(
                        "DELETE FROM \(table) WHERE device = ? AND seq <= ?", [device, last])
                }
            }
        }
    }

    /// Takes a new device id because the bucket shows that this database is a
    /// copy, or that it can't go on under `old`. What it hasn't announced waits
    /// under `old`. Does nothing if it has another id by now.
    public func leaveIdentity(_ old: DeviceID) async throws {
        try await transaction {
            guard try tables.deviceID() == old else { return }
            try takeNewIdentity(marker: try currentCopyMarker())
        }
        announceChange()
    }

    /// Another program can give the database a new id at any time.
    func checkIdentity(_ device: DeviceID) throws {
        guard try tables.deviceID() == device else { throw LogStoreError.identityChanged }
    }
}

extension ByteSource {
    /// Compares the bytes in pieces.
    func isEqual(to other: ByteSource) throws -> Bool {
        guard count == other.count else { return false }
        for start in stride(from: 0, to: count, by: LogStore.batchSize) {
            let range = start..<min(start + LogStore.batchSize, count)
            guard try read(range) == other.read(range) else { return false }
        }
        return true
    }
}
