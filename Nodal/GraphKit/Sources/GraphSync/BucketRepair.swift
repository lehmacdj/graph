import Foundation
import GraphEncryption
import GraphLogStore
import GraphStore

/// The second stage of a repair, once the changes that the bucket lacks are
/// marked as not sent (docs/storage-sync-next/rebuilding-and-recovery.md, The
/// repair). `Discovery` does the first one. The changes go as any others do, and
/// so do the files, beside the cycle. This finds the files that the bucket lacks,
/// also those of changes that it has, and says when all is done.
///
/// It lives only in memory. After a restart, it begins with the files again.
actor BucketRepair {
    private let remote: RemoteGraph
    private let store: LogStore
    private let files: FileUploads

    /// How far the files of the log have been looked for.
    private struct Search {
        /// The newest change when the files in the bucket were listed. What comes
        /// later is sent like any change, and the repair doesn't wait for it.
        var newest: Int64
        /// Nil at the end of the log.
        var next: Int64? = 0
        /// How many changes there were to send, and how many files had been
        /// uploaded before.
        var unsent: Int
        var uploadedBefore: Int
        var waiting = 0
    }
    private var search: Search?

    /// So many missing files are known at once, and the log is read on when some
    /// of them are done.
    static let mostFiles = 1_000

    init(remote: RemoteGraph, store: LogStore, files: FileUploads) {
        self.remote = remote
        self.store = store
        self.files = files
    }

    /// What is known of the bucket's files counts no more.
    func beginAgain() async throws {
        search = nil
        await files.beginAgain()
        try await store.endBlobListing()
    }

    /// Finds files that the bucket lacks and leaves them to `FileUploads`. To be
    /// called in each cycle of the second stage. If it is stopped, the next call
    /// goes on.
    func findFiles() async throws {
        // One that can't be uploaded doesn't hold up the repair. A change that
        // names it waits for it from now on, and a notice says why.
        let blocked = await files.blockedOfRepair
        let marked = try await store.markAsNotSent(Array(blocked.values))
        search?.unsent += marked
        await files.leaveToChanges(blocked)

        var search: Search
        if let known = self.search { search = known } else { search = try await listFiles() }
        self.search = search
        while let last = search.next, await files.countOfRepair < Self.mostFiles {
            try Task.checkCancellation()
            let found = try await store.filesInLog(after: last, through: search.newest)
            for (hash, change) in found.files
            where try await store.hasListedBlob(remote.keys.blobTag(hash)) == false {
                await files.addForRepair(hash, of: change)
            }
            search.unsent += try await store.markAsNotSent(found.damaged)
            search.waiting += found.waiting
            search.next = found.next
            self.search = search
        }
    }

    /// Lists `blobs/v1/` once, instead of looking for each file.
    private func listFiles() async throws -> Search {
        let newest = try await store.syncState().newestChange
        let search = Search(
            newest: newest, unsent: try await store.unsentCount(through: newest),
            uploadedBefore: await files.uploaded)
        try await store.beginBlobListing()
        try await remote.store.forEachPage(prefix: remote.root + "blobs/v1/") { page in
            try await store.addListedBlobs(page.objects.compactMap {
                guard case .blob(let tag) = ObjectName(
                    path: String($0.key.dropFirst(remote.root.count)))
                else { return nil }
                return tag
            })
        }
        try await store.finishBlobListing()
        return search
    }

    /// Whether everything is sent that can be.
    /// - Parameter heldBack: the changes that can't be, each with a notice.
    func isDone(heldBack: Set<Int64>) async throws -> Bool {
        guard let search, search.next == nil, await files.countOfRepair == 0 else { return false }
        return try await store.unsentCount(through: search.newest, except: heldBack) == 0
    }

    /// Ends the repair. The status must have been written before.
    /// - Parameter missing: the changes that the bucket still lacks, or nil if that
    ///   can't be told, since a newer program wrote part of the bucket.
    /// - Returns: nil if the repair begins again.
    func finish(missing: MissingChanges?) async throws -> RepairReport? {
        guard let search else { return nil }
        var found: Set<ContentHash> = []
        for hash in try await store.missingFiles()
        where try await store.hasListedBlob(remote.keys.blobTag(hash)) == true {
            found.insert(hash)
        }
        let left = try await store.unsentCount(through: search.newest)
        let uploaded = await files.uploaded - search.uploadedBefore
        guard let missingFiles = try await store.finishRepair(
            found: found, missing: await files.missingOfRepair, readAll: search.waiting == 0)
        else { return nil }
        var writers = ""
        if let missing { writers = try await store.writers(of: missing) }
        self.search = nil
        await files.endRepair()
        try await store.endBlobListing()
        // Those that have turned up here meanwhile follow at once.
        await files.lookAgain(for: try await store.missingFiles())
        return RepairReport(
            changes: search.unsent - left, files: uploaded, heldBack: left, missing: missing,
            writers: writers, missingFiles: missingFiles, waiting: search.waiting)
    }
}

/// What a repair did, for the user. After a restart of the engine in its second
/// stage, it counts only what was left then.
public struct RepairReport: Sendable, Equatable, CustomStringConvertible {
    /// How many changes and files the bucket lacked that it has now.
    public var changes: Int
    public var files: Int
    /// How many changes couldn't be sent, or the files that they name. The notices
    /// say why.
    public var heldBack: Int
    /// Changes that something names, and that neither the bucket nor this device
    /// has. Nil if that can't be told, since a newer program wrote part of the
    /// bucket.
    public var missing: MissingChanges?
    /// How many of these each device wrote.
    var writers: String
    /// How many files of current data neither the bucket nor this device has.
    public var missingFiles: Int
    /// Changes that wait for an update of this program, which couldn't tell which
    /// files they need.
    public var waiting: Int

    public var description: String {
        func count(_ number: Int, _ what: String) -> String {
            "\(number) \(what)\(number == 1 ? "" : "s")"
        }
        var lines = [
            changes == 0 && files == 0
                ? "The bucket lacked nothing that this device holds."
                : "The bucket lacked \(count(changes, "change")) and \(count(files, "file")) that "
                    + "this device holds. They are uploaded."
        ]
        if heldBack > 0 {
            lines.append(
                "\(count(heldBack, "change")) or the files of them can't be uploaded. The notices "
                    + "say why (upload-blocked)")
        }
        if let missing, !missing.isEmpty {
            lines.append("Still missing: \(count(missing.count, "change")) (\(writers)).")
        } else if missing == nil {
            lines.append(
                "A newer version of the program wrote part of the bucket. Update this one to tell "
                    + "whether something is still missing (upgrade-needed)")
        }
        if missingFiles > 0 {
            lines.append("The bucket still lacks \(count(missingFiles, "file")) of current data.")
        }
        if waiting > 0 {
            lines.append(
                "\(count(waiting, "change")) wait\(waiting == 1 ? "s" : "") for an update; run the "
                    + "repair again after it.")
        }
        lines.append(
            "Run \"ge sync repair\" on every other device too, and on backups. Each can only put "
                + "back what it holds.")
        return lines.joined(separator: "\n")
    }
}
