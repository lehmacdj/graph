import Foundation
import GraphLog
import GraphStore

/// The changes that the bucket lacks, by this device's log and the statuses.
public struct MissingChanges: Sendable, Equatable {
    /// Their numbers.
    public var changes = RangeSet<Int64>()
    /// How many of them this device holds.
    public var held = 0
    public var count = 0
    /// How many each device wrote. Of some, nobody knows who did (nil).
    public var writers: [DeviceID?: Int] = [:]

    public var isEmpty: Bool { count == 0 }

    fileprivate mutating func insert(_ change: Int64, by writer: DeviceID?, isHeld: Bool) {
        guard !changes.contains(change) else { return }
        changes.insert(contentsOf: change..<(change + 1))
        count += 1
        if isHeld { held += 1 }
        writers[writer, default: 0] += 1
    }
}

/// Noticing what the bucket lacks
/// (docs/storage-sync-next/discovery-and-upload.md, What the bucket lacks).
extension LogStore {
    /// Compares the bucket with what this device holds and what the statuses
    /// name. Only for the moment after a listing of all logs whose segments
    /// have all been read.
    public func missingChanges() throws -> MissingChanges {
        try read {
            var missing = MissingChanges()
            func writer(_ row: SQLRow) -> DeviceID? { row[1].blob.flatMap(DeviceID.init(bytes:)) }
            // Every row of `segment` is of a listed segment, or of one that a
            // listed one holds.
            try db.forEach(
                """
                SELECT n, device FROM change WHERE state <> 0 AND not_sent = 0
                  AND n NOT IN (SELECT change FROM segment_change) ORDER BY n
                """
            ) { missing.insert($0.int(0), by: writer($0), isHeld: true) }
            try addChangesNobodyHas(to: &missing)
            return missing
        }
    }

    /// The changes that this device lacks although something names them, at any moment.
    func changesNobodyHas() throws -> MissingChanges {
        var missing = MissingChanges()
        try addChangesNobodyHas(to: &missing)
        return missing
    }

    private func addChangesNobodyHas(to missing: inout MissingChanges) throws {
        try forEachNamedChange { missing.insert($0, by: $1, isHeld: false) }
        for row in try db.rows("SELECT last_ids FROM device") {
            for id in LogTables.ids(row.blob(0)) {
                if let change = try db.row("SELECT n FROM change WHERE id = ? AND state = 0", [id]) {
                    missing.insert(change.int(0), by: nil, isHeld: false)
                }
            }
        }
    }

    /// Goes through the changes that this device lacks and another one names as the
    /// one before it, which is of the same device, except after that took a new id.
    private func forEachNamedChange(_ body: (Int64, DeviceID?) throws -> Void) throws {
        try db.forEach(
            """
            SELECT c.n, p.device FROM change p JOIN change c ON c.n = p.previous
            WHERE c.state = 0
            """
        ) { try body($0.int(0), $0[1].blob.flatMap(DeviceID.init(bytes:))) }
    }

    /// What the last complete listing showed as missing.
    func recordedMissingChanges() throws -> MissingChanges {
        let recorded = try tables.ranges(SyncStateKey.missingChanges)
        var missing = MissingChanges()
        if recorded.isEmpty { return missing }
        for range in recorded.ranges {
            try db.forEach(
                "SELECT n, device FROM change WHERE n >= ? AND n < ? AND state <> 0",
                [range.lowerBound, range.upperBound]
            ) {
                missing.insert(
                    $0.int(0), by: $0[1].blob.flatMap(DeviceID.init(bytes:)), isHeld: true)
            }
        }
        try forEachNamedChange {
            if recorded.contains($0) { missing.insert($0, by: $1, isHeld: false) }
        }
        for range in recorded.subtracting(missing.changes).ranges {
            for change in range { missing.insert(change, by: nil, isHeld: false) }
        }
        return missing
    }

    /// How many of these changes this device holds, also if the user dismissed the notice of them.
    /// It may have the only copy.
    public func missingChangesHeld() throws -> Int {
        try read {
            try tables.ranges(SyncStateKey.missingChanges).ranges.reduce(0) { count, range in
                count + Int(try db.row(
                    "SELECT count(*) FROM change WHERE n >= ? AND n < ? AND state <> 0",
                    [range.lowerBound, range.upperBound])!.int(0))
            }
        }
    }

    /// Records that a listing of all logs is complete, and what it showed. A new
    /// device has read the history then, and can be written.
    /// - Parameter missing: nil if that can't be told, since a newer program
    ///   wrote part of the bucket.
    /// - Parameter needsUpgrade: whether anything in the bucket is of a newer
    ///   format.
    public func recordListing(missing: MissingChanges?, needsUpgrade: Bool) async throws {
        try await transaction(by: .engine) {
            try setListing(missing: missing, needsUpgrade: needsUpgrade)
        }
        announceChange()
    }

    /// The same, as part of a transaction.
    func setListing(missing: MissingChanges?, needsUpgrade: Bool) throws {
        try tables.setSyncState(SyncStateKey.lastListing, options.now())
        var unusable = try listedAsUnusable()
        if needsUpgrade { unusable.newer.insert(UnusableObjects.newerFormat) }
        try tables.setUnusableObjects(unusable)
        if try tables.maintenance() == .joining {
            try tables.setMaintenance(nil)
        }
        try tables.dropSyncState(SyncStateKey.joiningTotal)
        if !needsUpgrade, try !tables.hasChangesThatWaitForAnUpdate() {
            try tables.dropNotices(.upgradeNeeded)
        }
        // Part of the bucket can't be read, so what it lacked before still counts.
        if missing == nil, try tables.repairStage() != .reading { return try forgetWhatIsBack() }
        // A repair is about to find out, and nothing is said until then.
        guard let missing, !missing.isEmpty,
            try tables.repairStage() != .reading
        else {
            try tables.dropSyncState(SyncStateKey.missingChanges)
            try tables.dropNotices(.changesMissing)
            if missing?.isEmpty == true { try tables.dropSyncState(SyncStateKey.missingDismissed) }
            return
        }
        try tables.setRanges(SyncStateKey.missingChanges, missing.changes)
        let dismissed = try tables.ranges(SyncStateKey.missingDismissed)
            .intersection(missing.changes)
        try tables.setRanges(SyncStateKey.missingDismissed, dismissed)
        try setNotice(of: missing)
    }

    /// Takes changes out of the missing ones that the listing did show, or that a repair has just
    /// marked to be sent.
    private func forgetWhatIsBack() throws {
        try noLongerMissing(try tables.ranges(SyncStateKey.missingChanges).ranges.flatMap {
            try db.rows(
                """
                SELECT n FROM change WHERE n >= ? AND n < ?
                  AND (not_sent = 1 OR n IN (SELECT change FROM segment_change))
                """, [$0.lowerBound, $0.upperBound]).map { $0.int(0) }
        })
    }

    /// Takes changes that a segment from the bucket brought out of the missing
    /// ones, as part of the transaction that stores them.
    func noLongerMissing(_ changes: some Sequence<Int64>) throws {
        var missing = try tables.ranges(SyncStateKey.missingChanges)
        if missing.isEmpty { return }
        let before = missing
        for change in changes { missing.remove(contentsOf: change..<(change + 1)) }
        if missing == before { return }
        try tables.setRanges(SyncStateKey.missingChanges, missing)
        try setNotice(of: recordedMissingChanges())
    }

    /// Writes the notice anew, or drops it if nothing is missing that the user
    /// hasn't dismissed.
    func setNotice(of missing: MissingChanges) throws {
        let dismissed = try tables.ranges(SyncStateKey.missingDismissed)
        let isNew = !missing.changes.subtracting(dismissed).isEmpty
        try tables.setNotices(.changesMissing, isNew ? [try text(missing)] : [])
    }

    /// How many each device wrote, such as "MacBook: 3, iPhone: 1".
    public func writers(of missing: MissingChanges) throws -> String {
        let writers = try read {
            try missing.writers.sorted { $0.value > $1.value }.map { writer, count in
                "\(try writer.map(tables.label(of:)) ?? "a device that isn't known"): \(count)"
            }
        }
        return writers.prefix(5).joined(separator: ", ") + (writers.count > 5 ? ", …" : "")
    }

    /// Whether these changes are probably only to be sent, by a device that holds them: this one
    /// holds none of them, no status names one as being in the bucket, and no log there lacks a
    /// position that is announced, as one does that has lost something. A bucket that was set back
    /// can look the same, but then the device that wrote the changes notices the loss.
    private func areToBeSent(_ missing: MissingChanges) throws -> Bool {
        guard missing.held == 0, !missing.isEmpty else { return false }
        for row in try db.rows("SELECT last_ids FROM device") {
            for id in LogTables.ids(row.blob(0))
            where try db.row("SELECT 1 FROM change WHERE id = ? AND state = 0", [id]) != nil {
                return false
            }
        }
        return try hasAllAnnounced()
    }

    /// Whether the segments that this device has read fill each log up to the end that its status
    /// announces.
    private func hasAllAnnounced() throws -> Bool {
        try db.rows("SELECT device, count FROM device WHERE count > 0").allSatisfy { log in
            var last: Int64 = 0
            try db.forEach(
                "SELECT first, last FROM segment WHERE device = ? ORDER BY first", [log.blob(0)]
            ) { if $0.int(0) - 1 <= last { last = max(last, $0.int(1)) } }
            return last >= log.int(1)
        }
    }

    /// The part of the graph's history that no other device has sent yet, by what is here.
    public enum AwaitedHistory: Sendable {
        /// There isn't any change but this device's with the system nodes. The graph can also be a
        /// new one.
        case all
        /// Apart from system nodes, there are only changes that follow one that isn't here.
        case beginning
    }

    /// Nil if the beginning of the graph is here, or was lost, and while this device reads the
    /// history. The migration writes a graph as one change, whose files all go before it, and later
    /// edits can go before it too. Changes with only system nodes don't count as a beginning, since
    /// every program writes one when it opens an empty graph.
    public func awaitedHistory() throws -> AwaitedHistory? {
        try read {
            guard try tables.mode() == .synced, try tables.maintenance() == nil,
                try tables.syncState(SyncStateKey.lastListing) != nil
            else { return nil }
            // This is asked after each change of the database, so what is here by now has to end it: a
            // change with another node that follows the start of its log.
            var (last, fromStart, isOwn) = (Int64(0), Set<Int64>(), true)
            while let change = try db.row(
                """
                SELECT n, previous, device FROM change WHERE n > ? AND state <> 0
                ORDER BY n LIMIT 1
                """, [last])
            {
                last = change.int(0)
                guard change[1] == .null || fromStart.contains(change.int(1)) else {
                    return try lacksBeginning() ? .beginning : nil
                }
                fromStart.insert(last)
                if try lastNode(of: last).map(SystemNodes.fixedIDs.contains) == false { return nil }
                isOwn = try isOwn && DeviceID(uncheckedBytes: change.blob(2)) == tables.deviceID()
                // Nobody has so many of only system nodes.
                if fromStart.count == 10 { return nil }
            }
            return try isOwn && fromStart.allSatisfy(hasOnlySystemNodes) && hasAllAnnounced() ? .all : nil
        }
    }

    /// Whether each log here with more than system nodes begins with a change that isn't here yet, as
    /// far as the first ones show.
    private func lacksBeginning() throws -> Bool {
        var last: Int64 = 0
        while let start = try db.row(
            """
            SELECT n FROM change WHERE n > ? AND n <= 1000 AND state <> 0 AND previous IS NULL
            ORDER BY n LIMIT 1
            """, [last])
        {
            last = start.int(0)
            if try !hasOnlySystemNodes(change: last) { return false }
        }
        return try db.row(
            """
            SELECT 1 FROM change here JOIN change ON change.n = here.previous
            WHERE here.n <= 1000 AND here.state <> 0 AND change.state = 0 LIMIT 1
            """) != nil && hasAllAnnounced()
    }

    /// Of those that the change adds.
    private func lastNode(of change: Int64) throws -> NodeID? {
        try db.row("SELECT n FROM node WHERE change = ? ORDER BY idx DESC LIMIT 1", [change])
            .flatMap { NodeID($0.text(0)) }
    }

    private func hasOnlySystemNodes(change: Int64) throws -> Bool {
        // one more than there are, since another has to be among them then
        let most = Int64(SystemNodes.fixedIDs.count + 1)
        return try db.rows("SELECT n FROM node WHERE change = ? LIMIT ?", [change, most])
            .allSatisfy { NodeID($0.text(0)).map(SystemNodes.fixedIDs.contains) == true }
    }

    /// Whether a notice is about changes that are probably only to be sent.
    public static func isAboutUnsent(notice: String) -> Bool {
        notice.hasPrefix(NoticeKind.changesMissing.line("")) && notice.contains(probablyNotSent)
    }

    private static let probablyNotSent = "probably not sent yet"

    private func text(_ missing: MissingChanges) throws -> String {
        let word = shellQuoted(directory.path)
        let repair = shellCommand("ge sync repair", word)
        // A retired device refuses a repair.
        let run = try tables.isRetired(tables.deviceID())
            ? "After \(shellCommand("ge sync rejoin", word)), run" : "Run"
        let changes = missing.count == 1 ? "1 change" : "\(missing.count) changes"
        let lacking = "The bucket lacks \(changes) (\(try writers(of: missing)))"
        if try areToBeSent(missing) {
            return "\(lacking), \(Self.probablyNotSent), since the files of a change go first. "
                + "ge sync status on the device that wrote \(missing.count == 1 ? "it" : "them") says when "
                + "everything is sent. If it does and this notice stays, or if that device is gone, run "
                + "ge sync repair on every other device and on backups (changes-missing)"
        }
        var text = "\(lacking); this device holds \(missing.held) of them. "
        if missing.held > 0 {
            text += "\(run) \(repair) on this device, then on every other device and on backups"
        } else {
            text += "Run ge sync repair on every other device and on backups"
        }
        if missing.held < missing.count {
            text += ". What this device lacks too is missing or not sent yet: a device that holds "
                + "a change back shows why"
        }
        return text + " (changes-missing)"
    }
}

extension LogTables {
    /// Numbers of changes, as a JSON array of the first and last of each range.
    func ranges(_ key: String) throws -> RangeSet<Int64> {
        guard let text = try syncState(key)?.text,
            let pairs = try? JSONDecoder().decode([[Int64]].self, from: Data(text.utf8))
        else { return RangeSet() }
        return RangeSet(pairs.compactMap { pair in
            guard pair.count == 2, pair[0] <= pair[1], pair[1] < .max else { return nil }
            return pair[0]..<(pair[1] + 1)
        })
    }

    func setRanges(_ key: String, _ ranges: RangeSet<Int64>) throws {
        if ranges.isEmpty { return try dropSyncState(key) }
        let pairs = ranges.ranges.map { "[\($0.lowerBound),\($0.upperBound - 1)]" }
        try setSyncState(key, "[\(pairs.joined(separator: ","))]")
    }
}
