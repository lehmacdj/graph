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
    /// - Returns: false if there is no intact file of it here.
    func upload(_ blob: ContentHash, from blobs: ContentStore, cache: URL) async throws -> Bool {
        guard try blobs.isIntact(blob) else { return false }
        _ = try await putSealed(blobs.url(for: blob), as: .blob(keys.blobTag(blob)), cache: cache)
        return true
    }

    /// Seals a file into another, and uploads that.
    /// - Returns: the new version, and the length of the envelope.
    func putSealed(
        _ file: URL, as name: ObjectName, cache: URL
    ) async throws -> (ETag, Int) {
        let sealed = cache.appending(path: "sealed-\(UUID().uuidString)")
        defer { try? FileManager.default.removeItem(at: sealed) }
        let size = try seal(file, to: sealed, as: name)
        return (try await put(.file(sealed), as: name), size)
    }

    private func seal(_ file: URL, to sealed: URL, as name: ObjectName) throws -> Int {
        let input = try FileHandle(forReadingFrom: file)
        defer { try? input.close() }
        let length = try input.seekToEnd()
        try input.seek(toOffset: 0)
        guard FileManager.default.createFile(atPath: sealed.path, contents: nil) else {
            throw GraphStoreError.fileSystem(path: sealed.path, errno: errno)
        }
        let output = try FileHandle(forWritingTo: sealed)
        defer { try? output.close() }
        var sealer = try EnvelopeSealer(name: name, contentLength: Int(length), keys: keys) {
            try input.read(upToCount: $0) ?? Data()
        }
        while let piece = try sealer.next() { try output.write(contentsOf: piece) }
        return sealer.length
    }

    /// Writes an object whose name holds one plaintext, so it may be sent again
    /// when it isn't clear whether it arrived.
    func put(_ content: ObjectContent, as name: ObjectName) async throws -> ETag {
        var attempt = 0
        while true {
            do {
                return try await store.put(key(name), content)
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
            } catch let error where !(error is CancellationError) {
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
                throw BlobDownloadError.damaged(junk.description)
            }
        }
    }

    private func downloadOnce(_ hash: ContentHash) async throws {
        let name = ObjectName.blob(remote.keys.blobTag(hash))
        while true {
            guard let object = try await remote.store.head(remote.key(name)) else {
                throw BlobDownloadError.notInRemote
            }
            let writer = try store.blobs.writer()
            switch try await remote.readParts(
                name, size: object.size, etag: object.etag, partSize: RemoteGraph.partSize,
                write: writer.write)
            {
            case .absent: throw BlobDownloadError.notInRemote
            case .changed: continue  // uploaded again, in another envelope
            case .complete:
                // The name of the object is made from the content's hash, and
                // was checked.
                _ = try writer.finish()
                return
            }
        }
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
public enum BlobDownloadError: Error, Equatable, CustomStringConvertible {
    case notInRemote
    case damaged(String)

    public var description: String {
        switch self {
        case .notInRemote:
            return "The remote doesn't have the data. A device that has it can upload it with "
                + "ge sync repair (blob-not-in-remote)"
        case .damaged(let reason):
            return "The stored copy is damaged or was written with a wrong key: \(reason) "
                + "(blob-damaged)"
        }
    }
}
