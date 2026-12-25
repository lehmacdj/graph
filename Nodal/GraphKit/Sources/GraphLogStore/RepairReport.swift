import Foundation
import GraphStore

/// What the last repair of the bucket found, by what the database holds, so
/// that any program can show it. `description` is the text for the user.
public struct RepairReport: Sendable, Equatable, CustomStringConvertible {
    /// How many changes and files the bucket lacked that this device holds. Nil
    /// as long as it isn't known.
    public var changes: Int?
    public var files: Int?
    /// How many files of current versions the bucket still lacks. Nil until the
    /// repair has ended.
    public var missingFiles: Int?
    /// How many changes weren't sent when it ended.
    public var unsent: Int?
    /// When it ended, in milliseconds. Nil if it hasn't.
    public var finished: Int64?
    /// Whether something can't be uploaded, as the notices say.
    public var isBlocked: Bool
    /// How many changes the last complete listing showed as missing, and how many
    /// of them each device wrote.
    public var missingChanges: Int
    var writers: String
    /// Whether a newer program wrote part of the bucket, so that more may be
    /// missing.
    public var needsUpgrade: Bool
    /// Changes that wait for an update of this program, which couldn't tell which
    /// files they need.
    public var waiting: Int

    public var description: String {
        func count(_ number: Int, _ what: String) -> String {
            "\(number) \(what)\(number == 1 ? "" : "s")"
        }
        let isFinished = finished != nil
        let found = [changes.map { count($0, "change") }, files.map { count($0, "file") }]
            .compactMap(\.self).joined(separator: " and ")
        var lines: [String] = []
        if !isFinished, found.isEmpty {
            lines.append("The repair is still running.")
        } else if isFinished, changes == 0, files == 0 {
            lines.append("The bucket lacked nothing that this device holds.")
        } else if !found.isEmpty {
            lines.append("The bucket lacked \(found) that this device holds. "
                + (!isFinished ? "The repair is still running."
                    : unsent == 0 ? "They are uploaded." : "What could be uploaded is there now."))
        }
        if isFinished, let unsent, unsent > 0 {
            lines.append("When it ended, \(count(unsent, "change")) still "
                + "\(unsent == 1 ? "wasn't" : "weren't") sent.")
        }
        if isBlocked {
            lines.append("Something can't be uploaded. The notices say why (upload-blocked).")
        }
        if isFinished {
            if missingChanges > 0 {
                lines.append("Still missing: \(count(missingChanges, "change")) (\(writers)).")
            }
            if needsUpgrade {
                lines.append(
                    "Update this program to tell whether something else is missing "
                        + "(upgrade-needed).")
            }
            if let missingFiles, missingFiles > 0 {
                lines.append(
                    "The bucket still lacks \(count(missingFiles, "file")) of current data.")
            }
        }
        if waiting > 0 {
            lines.append(
                "\(count(waiting, "change")) wait\(waiting == 1 ? "s" : "") for an update; run the "
                    + "repair again after it.")
        }
        if isFinished {
            lines.append(
                "Run \"ge sync repair\" on every other device too, and on backups. Each can only "
                    + "put back what it holds.")
        }
        return lines.joined(separator: "\n")
    }
}

extension LogStore {
    /// Nil if no repair has begun since the last request, or if the stored value
    /// can't be read. This needs no engine.
    public func repairReport() throws -> RepairReport? {
        try read {
            guard let numbers = try tables.repairNumbers() else { return nil }
            let missing = try recordedMissingChanges()
            return RepairReport(
                changes: numbers.changes, files: numbers.files,
                missingFiles: numbers.missingFiles, unsent: numbers.unsent,
                finished: numbers.finished,
                isBlocked: try !tables.notices(.uploadBlocked).isEmpty,
                missingChanges: missing.count, writers: try writers(of: missing),
                needsUpgrade: try !tables.notices(.upgradeNeeded).isEmpty,
                waiting: try tables.syncState(SyncStateKey.repairUnread) == nil
                    ? 0
                    : Int(try db.row(
                        "SELECT count(*) FROM change WHERE state = 2 AND state IN (1, 2)")!.int(0)))
        }
    }
}

/// `sync_state.repair_report`.
struct RepairNumbers: Codable {
    var changes: Int?
    var files: Int?
    var missingFiles: Int?
    var unsent: Int?
    var finished: Int64?

    enum CodingKeys: String, CodingKey {
        case changes, files, unsent
        case missingFiles = "files_missing"
        case finished = "finished_ms"
    }
}

extension LogTables {
    func repairNumbers() throws -> RepairNumbers? { try json(SyncStateKey.repairReport) }

    /// If the value is damaged, only the numbers that come now are known.
    func changeRepairNumbers(_ change: (inout RepairNumbers) -> Void) throws {
        var numbers = try repairNumbers() ?? RepairNumbers()
        change(&numbers)
        try setJSON(SyncStateKey.repairReport, numbers)
    }
}
