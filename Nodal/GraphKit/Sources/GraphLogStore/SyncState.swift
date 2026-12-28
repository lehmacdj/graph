import Foundation
import GraphEncryption
import GraphLog
import GraphStore

/// What the sync engine goes by, as of one moment.
public struct SyncState: Sendable {
    public var graph: GraphID
    public var device: DeviceID
    public var mode: LogStore.Mode
    public var maintenance: Maintenance?
    /// Whether this device's id is retired, which is final.
    public var isRetired: Bool
    /// Nil if no repair of the bucket is asked for or going on.
    public var repair: RepairStage?
    /// Whether that was asked for since `beginRepair`.
    public var isRepairNew: Bool
    /// The bucket that the repair was asked for.
    public var repairRemote: SyncRemote?
    /// The bucket that this database syncs with. Nil if none was recorded.
    public var remote: SyncRemote?
    /// The graph's key, once it was found.
    public var key: KeyID?
    public var isFirstSyncPending: Bool
    public var isMergePending: Bool
    /// Whether the engine is asked to retire this device.
    public var isRetiring: Bool
    /// Whether the engine is asked to give this database a new device id.
    public var isRejoinRequested: Bool
    /// The device whose retired status the engine is writing, or has written without
    /// knowing yet whether that worked.
    public var retiring: DeviceID?
    /// What the user is to know of the engine's last pass.
    public var lastErrors: [String]
    public var lastError: String? { lastErrors.asOneText }
    /// The kind of work that each of them came from, in the engine's words. Empty if nobody said.
    public var lastErrorKinds: [String]
    /// Since when there has always been one, in milliseconds. That this device is retired is none.
    public var failingSince: Int64?
    /// When the last complete listing ended, in milliseconds.
    public var lastListing: Int64?
    /// By this device's clock, in milliseconds.
    public var now: Int64
    /// The largest number that a change has.
    public var newestChange: Int64
    /// Differs whenever anything was written meanwhile, by any program. Only
    /// one store's values can be compared.
    public var version: [Int64]

    /// Whether the engine may use the bucket at all. Otherwise something else has
    /// to happen first.
    public var mayConnect: Bool {
        mode == .synced && !isRetired && !isMergePending
            && (maintenance == nil || maintenance == .joining)
    }

    /// Whether the graph's place in the bucket is known to be right, so that it
    /// may be read and written.
    public var maySync: Bool { mayConnect && !isFirstSyncPending }

    /// Whether this device may send its changes and write its status.
    public var mayUpload: Bool {
        maySync && maintenance == nil && repair != .reading && !isRetiring
    }

    /// Whether this device may write that it is retired. It can still be joining. While
    /// it isn't known what the bucket lacks, no status may be written.
    public var mayRetire: Bool { maySync && isRetiring && repair != .reading }

    /// The bucket that an entry of the configuration gets if nobody names one: that of a move that
    /// was asked for, and otherwise the graph's. Nil if the database names none.
    public var remoteToConfigure: SyncRemote? { mode == .synced ? repairRemote ?? remote : nil }

    /// Whether the graph is still this device of the same graph in the same bucket.
    public func isPlace(of old: SyncState) -> Bool {
        (graph, device, mode, remote) == (old.graph, old.device, old.mode, old.remote)
            && isMergePending == old.isMergePending
    }

    /// Whether a move to the bucket that the configuration names was asked for, and no
    /// engine has begun with it. None does on a retired device.
    public func isMovePending(to configured: SyncRemote?) -> Bool {
        repair != nil && !isRetired && configured != remote && configured == repairRemote
    }

    /// Once a day. A time that is still to come is from a clock that was wrong.
    public var isListingDue: Bool {
        lastListing.map { $0 > now || now - $0 >= 86_400_000 } ?? true
    }
}

extension LogStore {
    public func syncState() throws -> SyncState {
        try read {
            let device = try tables.deviceID()
            func isSet(_ key: String) throws -> Bool { try tables.syncState(key)?.int64 == 1 }
            return SyncState(
                graph: try tables.graphID(), device: device, mode: try tables.mode(),
                maintenance: try tables.maintenance(), isRetired: try tables.isRetired(device),
                repair: try tables.repairStage(), isRepairNew: try tables.isRepairNew(),
                repairRemote: try tables.remote(SyncStateKey.repairRemote),
                remote: try tables.remote(SyncStateKey.remote),
                key: try tables.syncState(SyncStateKey.key)?.text.flatMap(KeyID.init(hex:)),
                isFirstSyncPending: try isSet(SyncStateKey.firstSyncPending),
                isMergePending: try tables.syncState(SyncStateKey.mergeRemote) != nil,
                isRetiring: try db.row(
                    "SELECT retire_requested_ms FROM device WHERE device = ?", [device]
                )?[0].int64 != nil,
                isRejoinRequested: try tables.syncState(SyncStateKey.rejoinRequested) != nil,
                retiring: try tables.syncState(SyncStateKey.retiring)?.text
                    .flatMap(DeviceID.init(hex:)),
                lastErrors: try tables.syncState(SyncStateKey.lastError)?.text?
                    .split(separator: "\n").map(String.init) ?? [],
                lastErrorKinds: try tables.syncState(SyncStateKey.lastErrorKinds)?.text?
                    .split(separator: "\n").map(String.init) ?? [],
                failingSince: try tables.syncState(SyncStateKey.failingSince)?.int64,
                lastListing: try tables.syncState(SyncStateKey.lastListing)?.int64,
                now: options.now(),
                newestChange: try db.row("SELECT max(n) FROM change")?.int(0) ?? 0,
                version: try ["PRAGMA data_version", "SELECT total_changes()"].map {
                    try db.row($0)!.int(0)
                })
        }
    }

    /// Records which key the graph's objects are sealed with. Only for one that
    /// has opened an object, or where there is none.
    public func recordKey(_ key: KeyID) async throws {
        try await transaction(by: .engine) {
            try tables.setSyncState(SyncStateKey.key, key.hex)
        }
        announceChange()
    }

    /// Records what the user is to know of the engine's last pass. Like the next
    /// function, it writes only if something changes, since the engine wakes
    /// when the database does.
    /// Each error is one line, so that its code can be told from the others'.
    /// - Parameter kinds: one word for each error, by which a later engine knows what ends it.
    public func setLastErrors(_ errors: [String], kinds: [String] = []) async throws {
        let text = errors.isEmpty ? nil : errors.map(\.asOneLine).joined(separator: "\n")
        let kinds = errors.isEmpty || kinds.isEmpty ? nil : kinds.joined(separator: "\n")
        let now = options.now()
        let isSame = try read {
            // An earlier version recorded an error without its time.
            try tables.syncState(SyncStateKey.lastError)?.text == text
                && tables.syncState(SyncStateKey.lastErrorKinds)?.text == kinds
                && tables.syncState(SyncStateKey.failingSince)?.int64
                    == text.flatMap { try tables.failingSince(with: $0, kinds: kinds, at: now) }
        }
        if isSame { return }
        try await transaction(by: .engine) {
            if let text {
                try tables.setLastError(text, kinds: kinds, at: now)
            } else {
                try tables.dropLastError()
            }
        }
        announceChange()
    }

    /// Takes the time from then until now out of the one for which syncing has failed, since
    /// nothing was tried in it.
    public func leaveOutOfFailing(since stop: Date) async throws {
        let stop = Int64(stop.timeIntervalSince1970 * 1_000)
        guard try read({ try tables.syncState(SyncStateKey.failingSince) }) != nil else { return }
        try await transaction(by: .request) {
            guard let since = try tables.syncState(SyncStateKey.failingSince)?.int64 else { return }
            let now = options.now()
            try tables.setSyncState(
                SyncStateKey.failingSince, min(now, since + max(0, now - max(stop, since))))
        }
        announceChange()
    }

    /// Makes these the notices of their kind.
    public func setNotices(_ kind: NoticeKind, _ texts: [String]) async throws {
        guard try read({ try tables.notices(kind) }) != texts.map(kind.line) else { return }
        try await transaction(by: .engine) { try tables.setNotices(kind, texts) }
        announceChange()
    }

    /// Drops the notices of a kind that contain the text.
    public func dropNotices(_ kind: NoticeKind, about text: String) async throws {
        let notices = try read { try tables.notices(kind) }
        if !notices.contains(where: { $0.contains(text) }) { return }
        try await transaction(by: .engine) { try tables.dropNotices(kind, about: text) }
        announceChange()
    }

    public func addNotice(_ kind: NoticeKind, _ text: String) async throws {
        guard try !read({ try tables.notices(kind) }).contains(kind.line(text)) else { return }
        try await transaction(by: .engine) { try tables.addNotice(kind, text) }
        announceChange()
    }
}

extension LogTables {
    func isRetired(_ device: DeviceID) throws -> Bool {
        try db.row("SELECT retired_ms FROM device WHERE device = ?", [device])?[0].int64 != nil
    }

    /// - Parameter now: since when it goes wrong, unless something else did before it.
    func setLastError(_ text: String, kinds: String? = nil, at now: Int64) throws {
        let since = try failingSince(with: text, kinds: kinds, at: now)
        try dropLastError()
        try setSyncState(SyncStateKey.lastError, text)
        if let kinds { try setSyncState(SyncStateKey.lastErrorKinds, kinds) }
        if let since { try setSyncState(SyncStateKey.failingSince, since) }
    }

    /// Since when syncing has failed if this is what goes wrong now. Nil if it only says that this
    /// device is retired, which nobody tries to end, or that files don't come: an app in the
    /// background sends and receives changes, and doesn't try to download files.
    fileprivate func failingSince(
        with text: String, kinds: String?, at now: Int64
    ) throws -> Int64? {
        if kinds?.split(separator: "\n").allSatisfy({ $0 == "downloads" }) == true { return nil }
        if text.split(separator: "\n").allSatisfy({ $0.hasSuffix("(device-retired)") }) { return nil }
        // One that is still to come is from a clock that was wrong.
        return min(try syncState(SyncStateKey.failingSince)?.int64 ?? now, now)
    }

    func dropLastError() throws {
        for key in [SyncStateKey.lastError, SyncStateKey.lastErrorKinds, SyncStateKey.failingSince] {
            try dropSyncState(key)
        }
    }

    func dropSyncState(_ key: String) throws {
        try db.run("DELETE FROM sync_state WHERE key = ?", [key])
    }

    func notices(_ kind: NoticeKind) throws -> [String] {
        try notices().filter { $0.hasPrefix(kind.line("")) }
    }

    func setNotices(_ kind: NoticeKind, _ texts: [String]) throws {
        if try notices(kind) == texts.map(kind.line) { return }
        try dropNotices(kind)
        for text in texts { try addNotice(kind, text) }
    }

    /// Drops the notices of a kind that contain the text.
    func dropNotices(_ kind: NoticeKind, about text: String) throws {
        let start = kind.line("")
        let kept = try notices(kind).filter { !$0.contains(text) }
        try setNotices(kind, kept.map { String($0.dropFirst(start.count)) })
    }

    /// The device's name, which the sync engine learned, with the first digits
    /// of its id where two have that name.
    func label(of device: DeviceID) throws -> String {
        let names = try db.rows("SELECT device, name FROM device WHERE name IS NOT NULL").map {
            (device: $0.blob(0), name: $0.text(1).trimmingCharacters(in: .whitespacesAndNewlines))
        }
        let shortID = String(device.hex.prefix(6))
        let name = names.first { $0.device == device.bytes }?.name ?? ""
        let isShared = names.filter { $0.name == name }.count > 1
        let label = name.isEmpty ? nil : isShared ? "\(name) (\(shortID))" : name
        guard try device == deviceID() else { return label ?? shortID }
        return label.map { "\($0) (this device)" } ?? "this device"
    }
}

extension NoticeKind {
    /// A notice is one line.
    func line(_ text: String) -> String {
        "\(rawValue): " + text.asOneLine
    }
}

extension String {
    fileprivate var asOneLine: String {
        split(whereSeparator: \.isNewline).joined(separator: " ")
    }
}

extension [String] {
    /// Errors as whoever reads them sees them.
    public var asOneText: String? { isEmpty ? nil : joined(separator: "; ") }
}
