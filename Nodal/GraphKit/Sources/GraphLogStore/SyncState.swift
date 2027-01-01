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
    /// The bucket that this database syncs with. Nil if none was recorded.
    public var remote: SyncRemote?
    /// The graph's key, once it was found.
    public var key: KeyID?
    public var isFirstSyncPending: Bool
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
    /// When the last look that read all that was new in the bucket began, in milliseconds. Only to
    /// be shown: a clock can be set back, so it answers no request.
    public var lastLook: Int64?
    /// The last request for a look, if no look has answered it.
    public var lookRequested: Int64?
    /// Whether a person asked for it.
    public var isLookOfPerson: Bool
    /// By this device's clock, in milliseconds.
    public var now: Int64
    /// The largest number that a change has.
    public var newestChange: Int64
    /// Differs whenever anything was written meanwhile, by any program. Only
    /// one store's values can be compared.
    public var version: [Int64]

    /// Where the graph is. The engine uses a bucket only if the configuration names the same.
    public var place: GraphPlace { GraphPlace(graph, remote) }

    /// Whether the engine may use the bucket at all. Otherwise something else has
    /// to happen first.
    public var mayConnect: Bool {
        mode == .synced && !isRetired && (maintenance == nil || maintenance == .joining)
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

    /// Whether the graph is still this device of the same graph in the same bucket.
    public func isPlace(of old: SyncState) -> Bool {
        (place, device, mode) == (old.place, old.device, old.mode)
    }

    /// Once a day. A time that is still to come is from a clock that was wrong.
    public var isListingDue: Bool {
        lastListing.map { $0 > now || now - $0 >= 86_400_000 } ?? true
    }
}

/// How a look into the bucket has ended that somebody asked for. The requests are numbered, and the
/// engine reads the last number before it looks. So this answers that request and all before it, and
/// a later one gets a look of its own.
public struct LookAnswer: Codable, Sendable, Equatable {
    public var request: Int64
    /// Why the look isn't complete. Nil if it is.
    public var problem: String?

    public init(request: Int64, problem: String? = nil) {
        (self.request, self.problem) = (request, problem)
    }
}

extension LogTables {
    fileprivate func lookAnswer() throws -> LookAnswer? {
        try syncState(SyncStateKey.lookAnswer)?.text.flatMap {
            try? JSONDecoder().decode(LookAnswer.self, from: Data($0.utf8))
        }
    }

    /// The last request, unless it is answered.
    fileprivate func lookRequested() throws -> Int64? {
        guard let request = try syncState(SyncStateKey.lookRequested)?.int64 else { return nil }
        return try lookAnswer().map { $0.request >= request } == true ? nil : request
    }

    fileprivate func isLookOfPerson() throws -> Bool {
        guard let request = try syncState(SyncStateKey.lookOfPerson)?.int64 else { return false }
        return try lookAnswer().map { $0.request < request } ?? true
    }

    @discardableResult
    fileprivate func addLookRequest() throws -> Int64 {
        let request = (try syncState(SyncStateKey.lookRequested)?.int64 ?? 0) + 1
        try setSyncState(SyncStateKey.lookRequested, request)
        return request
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
                remote: try tables.remote(SyncStateKey.remote),
                key: try tables.syncState(SyncStateKey.key)?.text.flatMap(KeyID.init(hex:)),
                isFirstSyncPending: try isSet(SyncStateKey.firstSyncPending),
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
                lastLook: try tables.syncState(SyncStateKey.lastLook)?.int64,
                lookRequested: try tables.lookRequested(),
                isLookOfPerson: try tables.isLookOfPerson(),
                now: options.now(),
                newestChange: try db.row("SELECT max(n) FROM change")?.int(0) ?? 0,
                version: try ["PRAGMA data_version", "SELECT total_changes()"].map {
                    try db.row($0)!.int(0)
                })
        }
    }

    /// Records the end of a look into the bucket.
    /// - Parameter began: when, if it was complete. What came into the bucket after that may not be
    ///   here.
    public func recordLook(began: Int64?, answer: LookAnswer? = nil) async throws {
        if began == nil, answer == nil { return }
        try await transaction(by: .engine) {
            if let began { try tables.setSyncState(SyncStateKey.lastLook, began) }
            if let answer { try tables.setJSON(SyncStateKey.lookAnswer, answer) }
        }
        tellOtherPrograms()
    }

    /// Asks the engine for a look into the bucket before the next one is due, because a person wants
    /// it, who may have corrected something there. So the changes whose upload failed are tried once
    /// too, and one file.
    /// - Parameter end: until when it tries while the database isn't free. No edit waits behind it.
    /// - Returns: the number of the request, for `lookAnswer`.
    @discardableResult
    public func requestLook(by end: ContinuousClock.Instant = .now) async throws -> Int64 {
        while true {
            do {
                let request = try await transaction(by: .passing) {
                    let request = try tables.addLookRequest()
                    try tables.setSyncState(SyncStateKey.lookOfPerson, request)
                    return request
                }
                announceChange()
                return request
            } catch GraphStoreError.sqlite(let code, _, _)
                where code & 0xff == 5 /* SQLITE_BUSY */ && .now < end
            {
                try await options.betweenTries()
            }
        }
    }

    /// Asks for a look on behalf of a program, for which nobody waits, and which makes nothing else
    /// due. It throws if the database isn't free, and
    /// asks for nothing if a look was complete within that time, or if one is asked for already.
    /// - Returns: whether it has asked.
    @discardableResult
    public func requestLookInPassing(unlessWithin time: Duration) async throws -> Bool {
        let recent = 0...Int64(time / .milliseconds(1))
        let hasAsked = try await transaction(by: .passing) {
            let last = try tables.syncState(SyncStateKey.lastLook)?.int64
            if let last, recent.contains(options.now() - last) { return false }
            if try tables.lookRequested() != nil { return false }
            try tables.addLookRequest()
            return true
        }
        if hasAsked { announceChange() }
        return hasAsked
    }

    /// Nil until a look has ended that began after the request, or was refused.
    public func lookAnswer(to request: Int64) throws -> LookAnswer? {
        try read { try tables.lookAnswer().flatMap { $0.request >= request ? $0 : nil } }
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
            try tables.leaveOutOfFailing(since: stop, until: options.now())
        }
        announceChange()
    }

    /// To be called when a try begins and when it ends. While syncing fails, it takes the time since
    /// the last call out of the one for which it has failed, if that is longer than an engine that
    /// runs leaves between two calls: the Mac slept, or no engine ran. All of it, since a sleeping Mac
    /// can wake now and then for a try. Nobody waits for it, so it throws if the database isn't free,
    /// and the next call does the same.
    public func noteTry(longestGap: Duration) async throws {
        let now = options.now()
        guard try read({ try tables.syncState(SyncStateKey.failingSince) }) != nil else { return }
        let last = try read { try tables.syncState(SyncStateKey.failingUntil)?.int64 }
        if let last, (0..<60_000).contains(now - last) { return }
        let gap = last.flatMap { now - $0 > Int64(longestGap / .milliseconds(1)) ? $0 : nil }
        try await transaction(by: .passing) {
            try tables.leaveOutOfFailing(since: gap ?? now, until: now)
        }
        if gap != nil { announceChange() }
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

    /// - Parameter part: a part of the text that notices about the same have, also if another version
    ///   has worded the rest differently. This one takes their place.
    public func addNotice(
        _ kind: NoticeKind, _ text: String, replacing part: String? = nil
    ) async throws {
        let line = kind.line(text)
        let same = try read { try tables.notices(kind) }
            .filter { $0 == line || part.map($0.contains) == true }
        if same == [line] { return }
        try await transaction(by: .engine) {
            if let part { try tables.dropNotices(kind, about: part) }
            _ = try tables.addNotice(kind, text)
        }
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
        let until = try syncState(SyncStateKey.failingUntil)?.int64
        try dropLastError()
        try setSyncState(SyncStateKey.lastError, text)
        if let kinds { try setSyncState(SyncStateKey.lastErrorKinds, kinds) }
        guard let since else { return }
        try setSyncState(SyncStateKey.failingSince, since)
        if let until { try setSyncState(SyncStateKey.failingUntil, until) }
    }

    fileprivate func leaveOutOfFailing(since stop: Int64, until now: Int64) throws {
        guard let since = try syncState(SyncStateKey.failingSince)?.int64 else { return }
        try setSyncState(
            SyncStateKey.failingSince, min(now, since + max(0, now - max(stop, since))))
        // So that none of it is left out twice.
        try setSyncState(SyncStateKey.failingUntil, now)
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
        for key in [
            SyncStateKey.lastError, SyncStateKey.lastErrorKinds, SyncStateKey.failingSince,
            SyncStateKey.failingUntil,
        ] { try dropSyncState(key) }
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
    public var asOneText: String? {
        isEmpty ? nil : reduce(into: []) { if !$0.contains($1) { $0.append($1) } }.joined(separator: "; ")
    }
}
