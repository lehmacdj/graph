import Foundation
import GraphEncryption
import GraphLogStore
import GraphStore

/// The second stage of a repair, once the changes that the bucket lacks are
/// marked as not sent (docs/storage-sync/rebuilding-and-recovery.md, The
/// repair). `Discovery` does the first one. The changes go as any others do, and
/// so do the files, beside the cycle. This finds the files that the bucket lacks,
/// also those of changes that it has, and says when all is done.
///
/// It lives only in memory. After a restart, it begins with the files again.
actor BucketRepair {
    private let remote: RemoteGraph
    private let store: LogStore
    private let files: FileUploads

    /// How far the files that the bucket lacks have been given to `FileUploads`.
    private struct Search {
        /// The newest change when the files in the bucket were listed. What comes
        /// later is sent like any change, and the repair doesn't wait for it.
        var newest: Int64
        /// Whether it could tell which files each change needs.
        var readAll = true
        var last: Int64 = 0
        var isAtEnd = false
    }
    private var search: Search?
    /// How many pages of files the listings since the last comparison have shown. Only more is
    /// progress, so that one that always fails at one page doesn't keep a program waiting.
    private var pagesOfFailed = 0

    /// So many missing files are in memory at once.
    private let mostFiles: Int

    init(remote: RemoteGraph, store: LogStore, files: FileUploads, mostFiles: Int) {
        self.remote = remote
        self.store = store
        self.files = files
        self.mostFiles = mostFiles
    }

    /// What is known of the bucket's files counts no more.
    func beginAgain() async throws {
        search = nil
        await files.beginAgain()
        try await store.endBlobListing()
    }

    /// Whether the files in the bucket are listed and compared. Until then no file
    /// is uploaded, since the report counts what the bucket lacked.
    var knowsFiles: Bool { search != nil }

    /// Finds files that the bucket lacks and leaves them to `FileUploads`. To be
    /// called in each cycle of the second stage.
    func findFiles() async throws {
        // One that can't be uploaded doesn't hold up the repair. A change that
        // names it waits for it from now on, and a notice says why.
        let blocked = await files.blockedOfRepair
        try await store.markAsNotSent(Array(blocked.values))
        await files.leaveToChanges(blocked)

        var search: Search
        if let known = self.search { search = known } else { search = try await compareFiles() }
        while !search.isAtEnd {
            // Those that wait for Wi-Fi can wait for days, and the others go on.
            let room = mostFiles - (await files.countOfRepair) + (await files.countOfRepairHeld)
            if room <= 0 { break }
            let some = try await store.lackingFiles(after: search.last, limit: room)
            // A change that waits for one may have had it uploaded already.
            for file in some
            where try await store.hasListedBlob(remote.keys.blobTag(file.hash)) == false {
                await files.addForRepair(file.hash, of: file.change)
            }
            search.last = some.last?.n ?? search.last
            search.isAtEnd = some.isEmpty
        }
        self.search = search
    }

    /// Lists `blobs/v1/` once, instead of looking for each file, and compares it
    /// with the files that the log names. If it is stopped, it begins again.
    private func compareFiles() async throws -> Search {
        var search = Search(newest: try await store.syncState().newestChange)
        try await store.beginBlobListing()
        var pages = 0
        try await remote.store.forEachPage(prefix: remote.root + "blobs/v1/") { page in
            try await store.addListedBlobs(page.objects.compactMap {
                guard case .blob(let tag) = ObjectName(
                    path: String($0.key.dropFirst(remote.root.count)))
                else { return nil }
                return tag
            })
            pages += 1
            if pages > pagesOfFailed {
                pagesOfFailed = pages
                remote.onProgress()
            }
        }
        await store.finishBlobListing()
        try await files.followListing()
        var held = 0
        var last: Int64? = 0
        while let from = last {
            try Task.checkCancellation()
            let found = try await store.filesInLog(after: from, through: search.newest)
            var lacking: [ContentHash: Int64] = [:]
            for (hash, change) in found.files {
                let isThere = try await store.hasListedBlob(remote.keys.blobTag(hash)) == true
                // A failure mustn't keep the file from being sent, which is what makes it safe.
                try? store.blobs.markAsInBucket(hash, isThere)
                if !isThere { lacking[hash] = change }
            }
            held += try await store.addLackingFiles(lacking)
            try await store.markAsNotSent(found.damaged)
            if found.hasWaiting { search.readAll = false }
            last = found.next
        }
        try await store.recordRepair(files: held)
        pagesOfFailed = 0
        return search
    }

    /// Whether everything is sent that can be.
    /// - Parameter heldBack: the changes that can't be, each with a notice.
    func isDone(heldBack: Set<Int64>) async throws -> Bool {
        try await isDone(but: 0, heldBack: heldBack)
    }

    /// Whether only large files that wait for Wi-Fi are left, and the changes that name them.
    func onlyWaitsForWiFi(heldBack: Set<Int64>) async throws -> Bool {
        let (count, changes) = (await files.countOfRepairHeld, await files.changesHeld)
        if count == 0, changes.isEmpty { return false }
        return try await isDone(but: count, heldBack: heldBack.union(changes))
    }

    private func isDone(but filesLeft: Int, heldBack: Set<Int64>) async throws -> Bool {
        guard let search, search.isAtEnd, await files.countOfRepair == filesLeft else { return false }
        return try await store.unsentCount(through: search.newest, except: heldBack) == 0
    }

    /// Ends the repair, unless it begins again. The status must have been written
    /// before.
    func finish() async throws {
        guard let search else { return }
        // One that was missing can have come here and been uploaded since.
        let missing = await files.missingOfRepair
        var found: Set<ContentHash> = []
        for hash in try await store.missingFiles().union(missing)
        where try await store.hasListedBlob(remote.keys.blobTag(hash)) == true {
            found.insert(hash)
        }
        let isFinished = try await store.finishRepair(
            found: found, missing: missing, blocked: await files.blocked,
            readAll: search.readAll)
        if isFinished { try await forget() }
    }

    /// Drops what is known for a repair that has ended.
    func forget() async throws {
        if search == nil { return }
        await files.endRepair()
        try await store.endBlobListing()
        // Those that have turned up here meanwhile follow at once.
        await files.lookAgain(for: try await store.missingFiles())
        search = nil
    }
}
