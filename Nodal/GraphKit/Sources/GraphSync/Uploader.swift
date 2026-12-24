import Foundation
import GraphEncryption
import GraphLog
import GraphLogStore
import GraphStore

/// Uploads segments of changes, each after the blobs that they name
/// (docs/storage-sync-next/discovery-and-upload.md, Upload). One of these lives
/// as long as its engine runs.
public actor Uploader {
    let remote: RemoteGraph
    let store: LogStore
    /// Where large objects are kept while they are sealed.
    let cache: URL
    /// The blobs of sent changes that neither this device nor the bucket has.
    private var missing: Set<ContentHash> = []

    public init(remote: RemoteGraph, store: LogStore, cache: URL) {
        self.remote = remote
        self.store = store
        self.cache = cache
    }

    /// Why a segment can't be uploaded now. The changes that don't need this
    /// blob can.
    public struct UploadBlocked: Error, Equatable {
        public var blob: ContentHash
        /// Follows "because".
        public var reason: String
    }

    public func upload(_ segment: PreparedSegment) async throws -> RemoteSegment {
        let missing = try await upload(segment.blobs)
        var tagger = remote.keys.segmentTagger
        let etag: ETag
        let name: ObjectName
        let size: Int
        switch segment.content {
        case .data(let content):
            tagger.update(content)
            name = .segment(
                device: segment.device, positions: segment.positions, tag: tagger.tagPrefix)
            let envelope = try remote.keys.seal(content, as: name)
            size = envelope.count
            etag = try await remote.put(.data(envelope), as: name)
        case .file(let file):
            let handle = try FileHandle(forReadingFrom: file)
            defer { try? handle.close() }
            while let piece = try handle.read(upToCount: 1_024 * 1_024), !piece.isEmpty {
                tagger.update(piece)
            }
            name = .segment(
                device: segment.device, positions: segment.positions, tag: tagger.tagPrefix)
            (etag, size) = try await remote.putSealed(file, as: name, cache: cache)
        }
        if !missing.isSubset(of: self.missing) {
            self.missing.formUnion(missing)
            try await store.noteMissingFiles(self.missing)
        }
        return RemoteSegment(
            device: segment.device, positions: segment.positions, tag: tagger.tagPrefix,
            size: Int64(size), etag: etag)
    }

    /// Changes the notice if the bucket has got files that were missing.
    public func checkMissingFiles() async throws {
        var found: Set<ContentHash> = []
        for blob in missing where try await remote.has(blob) { found.insert(blob) }
        if found.isEmpty { return }
        missing.subtract(found)
        try await store.noteMissingFiles(missing)
    }

    /// Uploads those of the blobs that the bucket lacks.
    /// - Returns: those that are missing here too. They don't hold up the
    ///   changes that name them.
    private func upload(_ blobs: Set<ContentHash>) async throws -> Set<ContentHash> {
        var missing: Set<ContentHash> = []
        for blob in blobs.sorted() {
            if try await remote.has(blob) { continue }
            do {
                if try await remote.upload(blob, from: store.blobs, cache: cache) { continue }
            } catch GraphStoreError.fileSystem(let path, let code)
                where path == store.blobs.url(for: blob).path
            {
                // Any other file is the engine's own, and no reason to give up
                // the blob: a later pass tries again.
                throw UploadBlocked(
                    blob: blob,
                    reason: "the file \(path) can't be read: \(String(cString: strerror(code))) "
                        + "(errno \(code)). If you delete it, they sync without it "
                        + "(unreadable-blob)")
            }
            missing.insert(blob)
        }
        return missing
    }
}
