import Foundation
import GraphStore

/// Asking the engine to retire a device or to let this one rejoin, and what it
/// records of that (docs/storage-sync-next/retiring-pausing-and-rejoining.md).
/// `DeviceRequest` makes these requests and waits for the engine. None of them
/// needs the engine lock. A paused graph is for the caller to refuse.
extension LogStore {
    /// How far a request to retire a device is. If nothing is asked, there is no error
    /// and the device isn't retired, the request was dropped.
    public struct RetirementProgress: Sendable, Equatable {
        public var isRequested: Bool
        /// Why the last request failed, with a code.
        public var error: String?
        public var isRetired: Bool
    }

    /// Nil if the database doesn't know the device.
    public func retirement(of device: DeviceID) throws -> RetirementProgress? {
        try read {
            try db.row(
                """
                SELECT retire_requested_ms, retire_error, retired_ms FROM device WHERE device = ?
                """, [device]
            ).map {
                RetirementProgress(
                    isRequested: $0[0].int64 != nil, error: $0[1].text,
                    isRetired: $0[2].int64 != nil)
            }
        }
    }

    /// Asks the engine to retire another device.
    public func requestRetirement(of device: DeviceID) async throws {
        try await transaction(by: .request) {
            try checkRequest()
            guard try device != tables.deviceID() else { throw LogStoreError.ownDevice }
            guard try !tables.isRetired(tables.deviceID()) else {
                throw LogStoreError.retiredDevice
            }
            try db.run(
                "UPDATE device SET retire_requested_ms = ?, retire_error = NULL WHERE device = ?",
                [options.now(), device])
            guard db.changes == 1 else {
                throw LogStoreError.deviceHasNoStatus(String(device.hex.prefix(6)))
            }
        }
        announceChange()
    }

    /// Asks the engine to retire this device, if nothing has to come before. The
    /// engine doesn't know of `isForced`, so whoever asks calls this until it is true:
    /// - always, a repair has to know what the bucket lacks. A graph whose first-sync
    ///   check hasn't ended has such a repair too;
    /// - unless it is forced, no repair is asked for or going on, and every change is
    ///   sent.
    ///
    /// From then on, the engine sends nothing more.
    /// - Returns: whether it has asked.
    public func requestOwnRetirement(isForced: Bool) async throws -> Bool {
        func isReady() throws -> Bool {
            let stage = try tables.repairStage()
            if isForced { return stage != .reading }
            return try stage == nil
                && db.row("SELECT 1 FROM change WHERE not_sent = 1 LIMIT 1") == nil
        }
        func check() throws {
            try checkRequest()
            guard try !tables.isRetired(tables.deviceID()) else {
                throw LogStoreError.retiredDevice
            }
        }
        let mayAsk = try read {
            try check()
            return try isReady()
        }
        guard mayAsk else { return false }
        let hasAsked = try await transaction(by: .request) {
            try check()
            guard try isReady() else { return false }
            // A device that is still joining has no row.
            try db.run(
                """
                INSERT INTO device (device, count, read_to, retire_requested_ms)
                VALUES (?, 0, 0, ?)
                ON CONFLICT (device) DO UPDATE SET
                  retire_requested_ms = excluded.retire_requested_ms, retire_error = NULL
                """, [try tables.deviceID(), options.now()])
            return true
        }
        if hasAsked { announceChange() }
        return hasAsked
    }

    /// Asks the engine to give this database a new device id.
    public func requestRejoin() async throws {
        try await transaction(by: .request) {
            try checkRequest()
            try tables.setSyncState(SyncStateKey.rejoinRequested, 1)
        }
        announceChange()
    }

    private func checkRequest() throws {
        guard try tables.mode() == .synced else { throw LogStoreError.notSynced }
        guard try tables.syncState(SyncStateKey.mergeRemote) == nil else {
            throw LogStoreError.mergePending(directory)
        }
    }

    // MARK: Ending requests

    /// Drops every request to retire a device or to rejoin.
    /// - Parameter error: why, if it isn't the user who drops them.
    public func dropRequests(because error: String? = nil) async throws {
        try await endRetirement(of: nil, error: error)
        try await dropRejoinRequest(because: error)
    }

    /// Ends the request to retire this device, or all of them, without a retirement.
    /// This and the next are flushed: a request that came back after the graph was
    /// resumed would be carried out long after the user asked.
    public func endRetirement(of device: DeviceID?, error: String?) async throws {
        let isAsked = "retire_requested_ms IS NOT NULL AND (?1 IS NULL OR device = ?1)"
        let which = device.map { SQLValue.blob($0.bytes) } ?? .null
        guard try read({ try db.row("SELECT 1 FROM device WHERE \(isAsked)", [which]) }) != nil
        else { return }
        try await transaction(by: .request, isFlushed: true) {
            try db.run(
                """
                UPDATE device SET retire_requested_ms = NULL, retire_error = ?2 WHERE \(isAsked)
                """, [which, error.map(SQLValue.text) ?? .null])
        }
        announceChange()
    }

    /// - Parameter error: goes to `last_error`.
    public func dropRejoinRequest(because error: String? = nil) async throws {
        guard try read({ try tables.syncState(SyncStateKey.rejoinRequested) }) != nil else {
            return
        }
        try await transaction(by: .request, isFlushed: true) {
            try tables.dropSyncState(SyncStateKey.rejoinRequested)
            if let error { try tables.setSyncState(SyncStateKey.lastError, error) }
        }
        announceChange()
    }

    // MARK: For the engine

    /// The devices that the engine is asked to retire.
    public func requestedRetirements() throws -> [DeviceID] {
        try read {
            try db.rows(
                "SELECT device FROM device WHERE retire_requested_ms IS NOT NULL ORDER BY device"
            ).map { DeviceID(uncheckedBytes: $0.blob(0)) }
        }
    }

    /// Carries out a request to rejoin: the database gets a new device id, and is
    /// otherwise as it was. The request goes in the same transaction, so that one
    /// request never gives two ids.
    /// - Returns: false if nothing is asked, or something else has to end first.
    public func becomeNewDevice() async throws -> Bool {
        let isNew = try await transaction(by: .engine, isFlushed: true) {
            guard try tables.syncState(SyncStateKey.rejoinRequested) != nil,
                try tables.mode() == .synced,
                try tables.syncState(SyncStateKey.firstSyncPending) == nil,
                try tables.syncState(SyncStateKey.mergeRemote) == nil
            else { return false }
            try tables.dropSyncState(SyncStateKey.rejoinRequested)
            // It would retire the old id, which a copy may use.
            try db.run(
                "UPDATE device SET retire_requested_ms = NULL, retire_error = NULL WHERE device = ?",
                [try tables.deviceID()])
            try tables.takeNewID()
            return true
        }
        if isNew { announceChange() }
        return isNew
    }

    /// A device's name as programs show it.
    public func label(of device: DeviceID) throws -> String {
        try read { try tables.label(of: device) }
    }
}

extension LogTables {
    /// What was said of the old id goes with it.
    func takeNewID() throws {
        try setMeta("device_id", DeviceID.random())
        try dropNotices(.retired)
        try dropSyncState(SyncStateKey.lastError)
    }
}
