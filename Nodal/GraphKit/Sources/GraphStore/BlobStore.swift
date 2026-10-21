import Darwin
import Foundation

/// The content-addressed blob directory of a graph: `blobs/<aa>/<hash>`.
public struct BlobStore: Sendable {
    /// The graph's `blobs` directory.
    public let root: URL

    public init(root: URL) {
        self.root = root
    }

    /// The path of a blob relative to the graph directory.
    public static func relativePath(for hash: BlobHash) -> String {
        let hex = hash.hex
        return "blobs/\(hex.prefix(2))/\(hex)"
    }

    public func url(for hash: BlobHash) -> URL {
        let hex = hash.hex
        return root.appending(path: String(hex.prefix(2))).appending(path: hex)
    }

    public func contains(_ hash: BlobHash) -> Bool {
        access(url(for: hash).path, F_OK) == 0
    }

    /// Stores `content` under its hash, returning the reference to put in a
    /// set-data action. Storing content that is already present (and intact)
    /// is a no-op. When this returns, the file is complete on stable storage,
    /// so the transaction that refers to it may commit.
    @discardableResult
    public func write(_ content: Data) throws(GraphStoreError) -> BlobRef {
        let ref = BlobRef(hash: BlobHash(of: content), size: UInt64(content.count))
        try write(content, hash: ref.hash)
        return ref
    }

    /// Stores content received from elsewhere, verifying that it has the
    /// expected hash.
    public func write(_ content: Data, expecting hash: BlobHash) throws(GraphStoreError) {
        let actual = BlobHash(of: content)
        guard actual == hash else { throw .blobHashMismatch(expected: hash, actual: actual) }
        try write(content, hash: hash)
    }

    /// Whether the blob is present with the content its name says. A file
    /// whose content does not match counts as absent.
    public func isIntact(_ hash: BlobHash) -> Bool {
        (try? read(hash, verify: true)) != nil
    }

    private func write(_ content: Data, hash: BlobHash) throws(GraphStoreError) {
        let destination = url(for: hash)
        if contains(hash) && isIntact(hash) { return }
        let directory = destination.deletingLastPathComponent()
        if mkdir(root.path, 0o755) != 0 && errno != EEXIST {
            throw .fileSystem(path: root.path, errno: errno)
        }
        if mkdir(directory.path, 0o755) != 0 && errno != EEXIST {
            throw .fileSystem(path: directory.path, errno: errno)
        }
        // The temporary file is in blobs/ itself, so the rename stays on one
        // file system and a blob file is either absent or complete.
        let temporary = root.appending(path: ".tmp-\(UUID().uuidString)")
        let fd = open(temporary.path, O_WRONLY | O_CREAT | O_EXCL | O_CLOEXEC, 0o644)
        guard fd >= 0 else { throw .fileSystem(path: temporary.path, errno: errno) }
        var failure: Int32?
        content.withUnsafeBytes { buffer in
            var offset = 0
            while offset < buffer.count {
                let n = Darwin.write(fd, buffer.baseAddress! + offset, buffer.count - offset)
                if n < 0 {
                    if errno == EINTR { continue }
                    failure = errno
                    return
                }
                offset += n
            }
        }
        // On Apple platforms plain fsync does not reach stable storage.
        if failure == nil && fcntl(fd, F_FULLFSYNC) != 0 && fsync(fd) != 0 { failure = errno }
        close(fd)
        if let failure {
            unlink(temporary.path)
            throw .fileSystem(path: temporary.path, errno: failure)
        }
        guard rename(temporary.path, destination.path) == 0 else {
            let code = errno
            unlink(temporary.path)
            throw .fileSystem(path: destination.path, errno: code)
        }
        // And the rename itself.
        let directoryFD = open(directory.path, O_RDONLY | O_CLOEXEC)
        if directoryFD >= 0 {
            if fcntl(directoryFD, F_FULLFSYNC) != 0 { fsync(directoryFD) }
            close(directoryFD)
        }
    }

    /// Reads a blob, optionally verifying its hash.
    public func read(_ hash: BlobHash, verify: Bool = false) throws(GraphStoreError) -> Data {
        let url = url(for: hash)
        let data: Data
        do {
            data = try Data(contentsOf: url, options: .mappedIfSafe)
        } catch {
            if !contains(hash) { throw .blobNotFound(hash) }
            let code = Int32((error as NSError).userInfo[NSUnderlyingErrorKey]
                .flatMap { ($0 as? NSError)?.code } ?? Int(EIO))
            throw .fileSystem(path: url.path, errno: code)
        }
        if verify {
            let actual = BlobHash(of: data)
            guard actual == hash else { throw .blobHashMismatch(expected: hash, actual: actual) }
        }
        return data
    }
}
