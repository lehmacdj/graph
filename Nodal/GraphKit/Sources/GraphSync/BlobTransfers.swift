import Darwin
import Foundation
import GraphEncryption
import GraphLog
import GraphLogStore
import GraphStore

extension RemoteGraph {
    func has(_ blob: ContentHash) async throws -> Bool {
        try await store.head(key(.blob(keys.blobTag(blob)))) != nil
    }

    /// Uploads a blob, whatever is there under its name.
    /// - Returns: false if there is no intact file of it here. That includes one
    ///   that changes again and again while it is sealed.
    /// - Parameter isIntact: for tests, which change the file right after it.
    func upload(
        _ blob: ContentHash, from blobs: ContentStore, cache: URL,
        isIntact: (@Sendable (ContentHash) throws -> Bool)? = nil
    ) async throws -> Bool {
        let isIntact = isIntact ?? blobs.isIntact
        for _ in 1...2 {
            guard try isIntact(blob) else { return false }
            do {
                try await putSealed(
                    blobs.url(for: blob), as: .blob(keys.blobTag(blob)), cache: cache)
                return true
            } catch SealingError.contentChanged {
                // Whether that is damage is for another look at the file to say.
            }
        }
        return false
    }

    /// Seals a file into another, and uploads that.
    func putSealed(_ file: URL, as name: ObjectName, cache: URL) async throws {
        let sealed = cache.appending(path: "sealed-\(UUID().uuidString)")
        defer { unlink(sealed.path) }
        try seal(file, to: sealed, as: name)
        try await put(.file(sealed), as: name)
    }

    private func seal(_ file: URL, to sealed: URL, as name: ObjectName) throws {
        let input = try LocalFile(file.path, O_RDONLY)
        let output = try LocalFile(sealed.path, O_WRONLY | O_CREAT | O_EXCL)
        var sealer = try EnvelopeSealer(
            name: name, contentLength: try input.size(), keys: keys, read: input.read(upTo:))
        while let piece = try sealer.next() {
            try Task.checkCancellation()
            try output.write(piece)
        }
    }

    /// Writes an object whose name holds one plaintext, so it may be sent again
    /// when it isn't clear whether it arrived.
    func put(_ content: ObjectContent, as name: ObjectName) async throws {
        var attempt = 0
        while true {
            do {
                try await store.put(key(name), content)
                return
            } catch let error as ObjectStoreError where error.mayHaveWritten {
                attempt += 1
                guard attempt < retries.attempts else { throw error }
                try await retries.pause(attempt)
            }
        }
    }
}

/// Downloads the blobs that clients want, and uploads those that the bucket
/// lacks when asked to (docs/storage-sync-next/blobs.md). It runs beside
/// discovery and the uploads of changes, which never wait for it.
public actor BlobTransfers {
    private let remote: RemoteGraph
    private let store: LogStore
    private let cache: URL
    private let now: @Sendable () -> ContinuousClock.Instant
    /// When to try again what failed. Kept only in memory, so a restart tries
    /// everything at once.
    private var retries: [ContentHash: ContinuousClock.Instant] = [:]

    public init(
        remote: RemoteGraph, store: LogStore, cache: URL,
        now: @escaping @Sendable () -> ContinuousClock.Instant = { .now }
    ) {
        self.remote = remote
        self.store = store
        self.cache = cache
        self.now = now
    }

    // MARK: Downloads

    /// Downloads what is wanted, one blob after the other. What a client asks
    /// for meanwhile comes next.
    /// - Returns: when to call this again because of blobs that failed.
    public func serveWants() async throws -> ContinuousClock.Instant? {
        while true {
            try Task.checkCancellation()
            let wants = try await store.wants()
            // A client that asks again after an error has set the attempts back.
            guard let want = wants.first(where: {
                $0.attempts == 0 || retries[$0.hash].map { $0 <= now() } ?? true
            }) else {
                let hashes = Set(wants.map(\.hash))
                retries = retries.filter { hashes.contains($0.key) }
                return retries.values.min()
            }
            do {
                try await download(want.hash)
                retries[want.hash] = nil
                try await store.fulfil(want.hash)
            } catch {
                // Nobody is to be told of a download that was only stopped.
                try rethrowCancellation(error)
                // 30 seconds, doubling up to an hour.
                let delay = min(30 * (1 << min(want.attempts, 7)), 3_600)
                retries[want.hash] = now() + .seconds(delay)
                try await store.recordFailure(of: want.hash, "\(error)")
            }
        }
    }

    private func download(_ hash: ContentHash) async throws {
        if try store.blobs.isIntact(hash) { return }
        do {
            try await downloadOnce(hash)
        } catch is JunkObject {
            // It may have been damaged on the way.
            try await remote.retries.pause(1)
            do {
                try await downloadOnce(hash)
            } catch let junk as JunkObject {
                throw BlobDownloadError.damaged(
                    object: remote.key(.blob(remote.keys.blobTag(hash))),
                    reason: junk.description)
            }
        }
    }

    private func downloadOnce(_ hash: ContentHash) async throws {
        let name = ObjectName.blob(remote.keys.blobTag(hash))
        for attempt in 1...remote.retries.attempts {
            guard let object = try await remote.store.head(remote.key(name)) else {
                throw BlobDownloadError.notInRemote
            }
            let writer = try store.blobs.writer()
            switch try await remote.readParts(
                name, of: object, partSize: RemoteGraph.partSize, write: writer.write)
            {
            case .absent: throw BlobDownloadError.notInRemote
            // It was uploaded again, in another envelope.
            case .changed: try await remote.retries.pause(attempt)
            case .complete:
                // The name of the object is made from the content's hash, and
                // was checked.
                _ = try writer.finish()
                return
            }
        }
        throw ObjectStoreError.replacedDuringDownload(remote.key(name))
    }

    // MARK: Uploads of what the bucket lacks

    /// Uploads every blob that a change refers to, that this device holds, and
    /// that the bucket lacks.
    /// - Returns: how many it uploaded, and the changes that are damaged, so
    ///   that it can't tell what they refer to.
    @discardableResult
    public func repairBucket() async throws -> (uploaded: Int, damaged: [HeldBackChange]) {
        let prefix = remote.root + "blobs/v1/"
        var present: Set<String> = []
        for object in try await remote.store.listAll(prefix: prefix).objects {
            present.insert(object.key)
        }
        var checked: Set<ContentHash> = []
        var count = 0
        var damaged: [HeldBackChange] = []
        var failure: (any Error)?
        var last: Int64? = 0
        while let first = last {
            let blobs: Set<ContentHash>
            let more: [HeldBackChange]
            (blobs, more, last) = try await store.blobsInLog(after: first)
            damaged += more
            for blob in blobs.subtracting(checked).sorted() {
                try Task.checkCancellation()
                checked.insert(blob)
                guard store.blobs.contains(blob),
                    !present.contains(remote.key(.blob(remote.keys.blobTag(blob))))
                else { continue }
                do {
                    if try await remote.upload(blob, from: store.blobs, cache: cache) { count += 1 }
                } catch let error as GraphStoreError {
                    failure = error  // one file can't be read; go on with the others
                }
            }
        }
        if let failure { throw failure }
        return (count, damaged)
    }
}

/// Why a wanted blob can't be downloaded.
public enum BlobDownloadError: Error, Equatable, CustomStringConvertible, LocalizedError {
    case notInRemote
    case damaged(object: String, reason: String)

    public var description: String {
        switch self {
        case .notInRemote:
            return "The remote doesn't have the data. A device that has it can upload it with "
                + "ge sync repair (blob-not-in-remote)"
        case .damaged(let object, let reason):
            return "The stored copy, \(object), is damaged or was written with a wrong key; "
                + "delete it in the bucket, then run ge sync repair on every device. "
                + "\(reason) (blob-damaged)"
        }
    }

    public var errorDescription: String? { description }
}
