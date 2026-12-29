import Foundation
import GraphStore

/// Asking the engine to retire a device or to let this one rejoin, and what it
/// records of that (docs/storage-sync-next/retiring-pausing-and-rejoining.md).
/// `DeviceRequest` makes these requests and waits for the engine. None of them
/// needs the engine lock. A paused graph is for the caller to refuse.
///
/// A request is the time at which the program that asked last said that it waits. The
/// engine carries out none that is older than `mostAge`.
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

    /// What a call of `requestOwnRetirement` has done.
    public enum OwnRetirement: Sendable {
        case isAsked
        /// Everything is sent, and a complete listing is due that has to confirm it.
        case awaitsListing
        case hasToWait
    }

    /// Asks the engine to retire this device, if nothing has to come before. The
    /// engine doesn't know of `isForced`, so whoever asks calls this until it is true:
    /// - always, a repair has to know what the bucket lacks. A graph whose first-sync
    ///   check hasn't ended has such a repair too;
    /// - unless it is forced, no repair is asked for or going on, and every change is
    ///   sent, and every file that was missing and is here again. Then a complete listing
    ///   has to confirm it: the bucket can lack a change that is marked as sent, and what
    ///   `missing_changes` says from an earlier listing can be too old. And the log hasn't lost
    ///   changes, which no mark says anything of any more.
    ///
    /// From then on, the engine sends nothing more.
    /// - Parameter device: the id that the user saw. After a rejoin meanwhile, this throws
    ///   `lookAgain`, since it would retire the new device.
    /// - Parameter awaitsListing: whether the last call returned that. A listing from before
    ///   doesn't count, except one that is still going on. Nor does one that ended long ago,
    ///   for example since whoever asks was stopped meanwhile.
    public func requestOwnRetirement(
        of device: DeviceID, isForced: Bool, awaitsListing: Bool = false
    ) async throws -> OwnRetirement {
        func next() throws -> OwnRetirement {
            guard try tables.deviceID() == device else { throw LogStoreError.lookAgain }
            guard try !tables.isRetired(device) else { throw LogStoreError.retiredDevice }
            let stage = try tables.repairStage()
            if isForced { return stage == .reading ? .hasToWait : .isAsked }
            guard stage == nil else { return .hasToWait }
            let missing = try missingChangesHeld()
            if missing > 0 { throw LogStoreError.bucketLacksChanges(missing, directory) }
            guard try db.row("SELECT 1 FROM change WHERE not_sent = 1 LIMIT 1") == nil,
                try returnedFiles().isEmpty
            else { return .hasToWait }
            // It takes no edits yet, so all that it holds came from the bucket.
            if try tables.maintenance() == .joining { return .isAsked }
            guard awaitsListing,
                let listed = try tables.syncState(SyncStateKey.lastListing)?.int64,
                0...Self.mostAge ~= options.now() - listed
            else { return .awaitsListing }
            guard try tables.unusableObjects().newer.isEmpty else {
                throw LogStoreError.listingNeedsUpgrade(directory)
            }
            if try tables.lacksNumbers() { throw LogStoreError.lostChangesMayBeUnsent(directory) }
            return .isAsked
        }
        let (now, isDue) = try read {
            try checkRequest()
            return (try next(), try tables.syncState(SyncStateKey.lastListing) == nil)
        }
        if now == .hasToWait || now == .awaitsListing && awaitsListing && isDue { return now }
        let written = try await transaction(by: .request) {
            try checkRequest()
            let now = try next()
            switch now {
            case .hasToWait: break
            case .awaitsListing:
                // That makes one due.
                try tables.dropSyncState(SyncStateKey.lastListing)
            case .isAsked:
                // A device that is still joining has no row.
                try db.run(
                    """
                    INSERT INTO device (device, count, read_to, retire_requested_ms)
                    VALUES (?, 0, 0, ?)
                    ON CONFLICT (device) DO UPDATE SET
                      retire_requested_ms = excluded.retire_requested_ms, retire_error = NULL
                    """, [device, options.now()])
            }
            return now
        }
        if written != .hasToWait { announceChange() }
        return written
    }

    /// Asks the engine to give this database a new device id.
    /// - Parameter device: the id that the user saw. If another request has replaced it
    ///   meanwhile, nothing is asked.
    public func requestRejoin(of device: DeviceID) async throws {
        try await transaction(by: .request) {
            try checkRequest()
            guard try tables.deviceID() == device else { return }
            try tables.setSyncState(SyncStateKey.rejoinRequested, options.now())
        }
        announceChange()
    }

    /// Says that the program that asked still waits. This tells nobody, and changes only
    /// a request that is still there.
    /// - Parameter device: whose retirement it asked for, or nil for a rejoin.
    public func renewRequest(of device: DeviceID?) async throws {
        try await transaction(by: .request) {
            if let device {
                try db.run(
                    """
                    UPDATE device SET retire_requested_ms = ?
                    WHERE device = ? AND retire_requested_ms IS NOT NULL
                    """, [options.now(), device])
            } else if try tables.syncState(SyncStateKey.rejoinRequested) != nil {
                try tables.setSyncState(SyncStateKey.rejoinRequested, options.now())
            }
        }
    }

    private func checkRequest() throws {
        guard try tables.mode() == .synced else { throw LogStoreError.notSynced }
    }

    // MARK: Ending requests

    /// In milliseconds, and in both directions, as the clock can be changed.
    static let mostAge: Int64 = 60_000

    /// Drops the requests of programs that no longer say that they wait.
    private func dropExpired() throws {
        let times = options.now() - Self.mostAge...options.now() + Self.mostAge
        try db.run(
            """
            UPDATE device SET retire_requested_ms = NULL
            WHERE retire_requested_ms NOT BETWEEN ? AND ?
            """, [times.lowerBound, times.upperBound])
        if let time = try tables.syncState(SyncStateKey.rejoinRequested)?.int64,
            !times.contains(time)
        {
            try tables.dropSyncState(SyncStateKey.rejoinRequested)
        }
    }

    /// Drops every request to retire a device or to rejoin.
    /// - Parameter error: why, if it isn't the user who drops them.
    public func dropRequests(because error: String? = nil) async throws {
        try await endRetirement(of: nil, error: error)
        try await dropRejoinRequest(because: error)
    }

    /// Takes back the request of a program that stops waiting for it.
    /// - Parameter device: as for `renewRequest`.
    /// - Parameter source: the graph when it asked. If the graph has left that bucket, the
    ///   request went with it, as one to rejoin does with the device id. What is asked now
    ///   is another program's.
    public func takeBackRequest(of device: DeviceID?, from source: SyncState) async throws {
        try await transaction(by: .request) {
            let state = try syncState()
            guard (state.graph, state.remote) == (source.graph, source.remote) else { return }
            if let device {
                try db.run(
                    """
                    UPDATE device SET retire_requested_ms = NULL, retire_error = NULL
                    WHERE device = ? AND retire_requested_ms IS NOT NULL
                    """, [device])
            } else if state.device == source.device {
                try tables.dropSyncState(SyncStateKey.rejoinRequested)
            }
        }
        announceChange()
    }

    /// Ends the request to retire this device, or all of them, without a retirement.
    public func endRetirement(of device: DeviceID?, error: String?) async throws {
        let isAsked = "retire_requested_ms IS NOT NULL AND (?1 IS NULL OR device = ?1)"
        let which = device.map { SQLValue.blob($0.bytes) } ?? .null
        guard try read({ try db.row("SELECT 1 FROM device WHERE \(isAsked)", [which]) }) != nil
        else { return }
        try await transaction(by: .request) {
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
        try await transaction(by: .request) {
            try tables.dropSyncState(SyncStateKey.rejoinRequested)
            if let error { try tables.setLastError(error, at: options.now()) }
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

    /// To be called right before each attempt to write that a device is retired. It notes
    /// that the write begins, since a program that stops waiting can't take it back any
    /// more. `record` or `forgetRetiring` ends that. Throws `RequestIsGone` if nobody
    /// waits any longer, or if a repair of the bucket has to come first.
    /// - Parameter isStopped: whether the graph is paused now, or has a recovery's mark. Then
    ///   this throws `GraphIsStopped`, and the request stays.
    public func beginRetirement(
        of device: DeviceID, isStopped: @Sendable () -> Bool
    ) async throws {
        let mayWrite = try await transaction(by: .engine) {
            if isStopped() { throw GraphIsStopped() }
            try dropExpired()
            let state = try syncState()
            guard try requestedRetirements().contains(device),
                device == state.device ? state.mayRetire : state.maySync
            else { return false }
            try tables.setSyncState(SyncStateKey.retiring, device.hex)
            return true
        }
        guard mayWrite else {
            announceChange()
            throw RequestIsGone()
        }
    }

    /// Records that the write has ended without a retirement.
    public func forgetRetiring() async throws {
        guard try syncState().retiring != nil else { return }
        try await transaction(by: .engine) { try tables.dropSyncState(SyncStateKey.retiring) }
        announceChange()
    }

    /// Carries out a request to rejoin: the database gets a new device id, and is
    /// otherwise as it was. The request goes in the same transaction, so that one
    /// request never gives two ids.
    /// - Parameter isStopped: as for `beginRetirement`.
    /// - Returns: false if nobody waits for it any longer, or something else has to end first.
    public func becomeNewDevice(isStopped: @Sendable () -> Bool) async throws -> Bool {
        try Task.checkCancellation()
        let isNew = try await transaction(by: .engine, isFlushed: true) {
            if isStopped() { throw GraphIsStopped() }
            try dropExpired()
            guard try tables.syncState(SyncStateKey.rejoinRequested) != nil,
                try tables.mode() == .synced,
                try tables.syncState(SyncStateKey.firstSyncPending) == nil
            else { return false }
            try tables.dropSyncState(SyncStateKey.rejoinRequested)
            // It would retire the old id, which a copy may use.
            try db.run(
                "UPDATE device SET retire_requested_ms = NULL, retire_error = NULL WHERE device = ?",
                [try tables.deviceID()])
            try tables.takeNewID()
            try setNotice(of: recordedMissingChanges())
            return true
        }
        announceChange()
        return isNew
    }

    /// The other device that a person means.
    /// - Parameter text: its short id, more of its id, or its name.
    public func device(named text: String) throws -> DeviceID {
        func isPrefix(of device: DeviceID) -> Bool {
            text.count >= 6 && device.hex.hasPrefix(text.lowercased())
        }
        let own = try deviceID()
        let found = try devices().filter {
            isPrefix(of: $0.device)
                || !text.isEmpty
                    && $0.name.trimmingCharacters(in: .whitespacesAndNewlines) == text
        }
        guard found.count < 2 else {
            throw LogStoreError.severalDevices(
                text,
                try found.map {
                    "\($0.device.hex) \(try label(of: $0.device))"
                        + ($0.retired == nil ? "" : ", retired")
                })
        }
        // One that is still joining has no row.
        if found.first?.device == own || found.isEmpty && isPrefix(of: own) {
            throw LogStoreError.ownDevice
        }
        guard let device = found.first?.device else { throw LogStoreError.deviceNotFound(text) }
        return device
    }

    /// A device's name as programs show it.
    public func label(of device: DeviceID) throws -> String {
        try read { try tables.label(of: device) }
    }
}

/// Nobody waits for it any longer, or a repair of the bucket comes first.
public struct RequestIsGone: Error {}

/// The graph is paused or has a recovery's mark, so no request is carried out.
public struct GraphIsStopped: Error {}

extension LogTables {
    /// What was said of the old id goes with it.
    func takeNewID() throws {
        try setMeta("device_id", DeviceID.random())
        try dropNotices(.retired)
        try dropLastError()
    }
}
