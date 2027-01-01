import Foundation
import GraphEncryption
import GraphLog
import GraphStore

/// Files that wait for Wi-Fi before they are uploaded (docs/storage-sync/blobs.md, Blobs the remote lacks).
extension LogStore {
    /// A file above this size, in bytes, costs too much to be moved without being asked: the app
    /// doesn't download it when its node is opened, and it isn't uploaded over mobile data.
    public static let largestUnaskedFile: UInt64 = 20_000_000

    /// What `sendAnywhere` has allowed, for `takeBack`.
    public struct SendingPermission: Sendable {
        fileprivate var last: Int64
        fileprivate let before: Int64?
    }

    /// Lets the large files that wait for Wi-Fi go up over any connection. Those of later changes
    /// wait again.
    /// - Parameter earlier: one that this one is to be taken back together with.
    @discardableResult
    public func sendAnywhere(after earlier: SendingPermission? = nil) async throws -> SendingPermission {
        let permission = try await transaction(by: .request) {
            guard try tables.mode() == .synced else { throw LogStoreError.notSynced }
            let newest = try db.row("SELECT ifnull(max(n), 0) FROM change")!.int(0)
            let before = try db.row("SELECT value FROM meta WHERE key = 'send_anywhere'")?.int(0)
            try tables.setMeta("send_anywhere", newest)
            return SendingPermission(last: newest, before: earlier == nil ? before : earlier!.before)
        }
        announceChange()
        return permission
    }

    /// What isn't sent yet waits again, unless somebody has allowed it otherwise.
    public func takeBack(_ permission: SendingPermission) async throws {
        try await transaction(by: .request) {
            guard try db.row("SELECT value FROM meta WHERE key = 'send_anywhere'")?.int(0) == permission.last
            else { return }
            if let before = permission.before {
                try tables.setMeta("send_anywhere", before)
            } else {
                try db.run("DELETE FROM meta WHERE key = 'send_anywhere'")
            }
        }
        announceChange()
    }

    /// The number of the last change whose files may be uploaded over any connection, however large
    /// they are. Nil if none may.
    package func sendingAnywhere() throws -> Int64? {
        try read { try db.row("SELECT value FROM meta WHERE key = 'send_anywhere'")?.int(0) }
    }

    /// Ends that, unless a client has allowed more since.
    package func endSendingAnywhere(_ last: Int64) async throws {
        try await transaction(by: .engine) {
            try db.run("DELETE FROM meta WHERE key = 'send_anywhere' AND value = ?", [last])
        }
    }

    /// Whether a file of a current version is here that waits for Wi-Fi before it is uploaded.
    package func hasLargeFile() throws -> Bool {
        let hashes = try read {
            try db.rows(
                "SELECT DISTINCT hash FROM data WHERE hash IS NOT NULL AND size > ?",
                [Int64(Self.largestUnaskedFile)]
            ).map { ContentHash(uncheckedBytes: $0.blob(0)) }
        }
        return hashes.contains(where: blobs.contains)
    }

    /// What keeps the engine from sending, for a program that waits until it has sent something.
    package func obstacleToSending(_ state: SyncState) throws -> String? {
        try state.lastError ?? (activity().held == nil ? nil : EngineActivity.Held.advice(directory))
    }
}

extension EngineActivity {
    public static let whatIsMobileData = "A hotspot and Low Data Mode count as mobile data."
}

extension EngineActivity.Held {
    /// Always said, since one change can hold thousands of nodes.
    public static let whatAnImportDoes = "An import is one change, so all of it waits."

    /// Such as "3 changes wait for Wi-Fi because of 1 large file (340 MB)".
    public var description: String {
        if changes == 0 { return "\(largeFiles) \(files == 1 ? "waits" : "wait") for Wi-Fi" }
        return "\(Self.count(changes, "change")) \(changes == 1 ? "waits" : "wait") for Wi-Fi because of "
            + largeFiles
    }

    /// Such as "1 large file (340 MB)".
    package var largeFiles: String { "\(Self.count(files, "large file")) (\(shownSize))" }

    public var shownSize: String { LogStoreError.size(size) }

    private static func count(_ number: Int, _ what: String) -> String {
        "\(number.formatted(.number.locale(LogStoreError.english))) \(what)\(number == 1 ? "" : "s")"
    }

    /// For whoever waits for the upload. It has no numbers, since each change of them would be said
    /// again.
    package static func advice(_ directory: URL) -> String {
        "Files above 20 MB wait for Wi-Fi, and so do the changes that name them. "
            + "\(EngineActivity.whatIsMobileData) \(whatAnImportDoes) \(command(directory)) them now, "
            + "over any connection (waiting-for-wifi)"
    }

    /// What waits, and how to send it.
    package func line(_ directory: URL) -> String {
        "\(self). \(Self.whatAnImportDoes) \(Self.command(directory)) \(files == 1 ? "it" : "them") now, "
            + "over any connection"
    }

    private static func command(_ directory: URL) -> String {
        shellCommand("ge sync now", shellQuoted(directory.path), "--large-files") + " sends"
    }
}
