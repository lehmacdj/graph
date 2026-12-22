import CryptoKit
import Darwin
import Foundation
import GraphEncryption
import GraphLog
import GraphStore

/// The blob files of a graph, `blobs/<aa>/<hash>`, each named by the SHA-256
/// hash of its content (docs/storage-sync-next/blobs.md, The local store).
public struct ContentStore: Sendable {
    /// Writers refuse larger content.
    public static let maximumSize: UInt64 = 4 * 1_024 * 1_024 * 1_024
    private static let pieceSize = 1_024 * 1_024

    /// The graph's `blobs` directory.
    public let root: URL

    public init(root: URL) { self.root = root }

    public func url(for hash: ContentHash) -> URL {
        root.appending(path: String(hash.hex.prefix(2))).appending(path: hash.hex)
    }

    /// Whether the blob's file is there. Only reading it tells whether it is
    /// intact.
    public func contains(_ hash: ContentHash) -> Bool {
        access(url(for: hash).path, F_OK) == 0
    }

    /// Stores the content. When this returns, the file is complete on stable
    /// storage, so a transaction that refers to it may commit.
    public func store(_ content: Data) throws -> DataContent {
        var rest = content[...]
        return try store {
            defer { rest = rest.dropFirst(Self.pieceSize) }
            return Data(rest.prefix(Self.pieceSize))
        }
    }

    /// Stores a copy of the file's content, read in pieces.
    public func store(contentsOf file: URL) throws -> DataContent {
        let fd = try Self.open(file.path, O_RDONLY)
        defer { close(fd) }
        return try store { try Self.read(fd, file.path) }
    }

    /// The blob's content, checked against its name.
    public func read(_ hash: ContentHash) throws -> Data {
        guard contains(hash) else { throw LogStoreError.blobMissing(hash) }
        let file = url(for: hash)
        let fd = try Self.open(file.path, O_RDONLY)
        defer { close(fd) }
        var content = Data()
        while case let piece = try Self.read(fd, file.path), !piece.isEmpty {
            content.append(piece)
        }
        guard ContentHash(of: content) == hash else { throw LogStoreError.blobDamaged(hash) }
        return content
    }

    /// Whether the blob's file holds what its name says. One that doesn't
    /// counts as absent.
    public func isIntact(_ hash: ContentHash) throws -> Bool {
        guard contains(hash) else { return false }
        let file = url(for: hash)
        let fd = try Self.open(file.path, O_RDONLY)
        defer { close(fd) }
        var hasher = SHA256()
        while case let piece = try Self.read(fd, file.path), !piece.isEmpty {
            hasher.update(data: piece)
        }
        return Data(hasher.finalize()) == hash.bytes
    }

    /// Writes the pieces, up to an empty one, to a temporary file, and then
    /// gives it its name.
    private func store(_ nextPiece: () throws -> Data) throws -> DataContent {
        try Self.makeDirectory(root)
        let temporary = root.appending(path: ".tmp-\(UUID().uuidString)")
        let fd = try Self.open(temporary.path, O_WRONLY | O_CREAT | O_EXCL)
        var isStored = false
        defer { if !isStored { unlink(temporary.path) } }
        var hasher = SHA256()
        var size: UInt64 = 0
        do {
            defer { close(fd) }
            while case let piece = try nextPiece(), !piece.isEmpty {
                size += UInt64(piece.count)
                guard size <= Self.maximumSize else {
                    throw LogStoreError.blobTooLarge(bytes: size)
                }
                hasher.update(data: piece)
                try Self.write(piece, to: fd, temporary.path)
            }
            try Self.flush(fd, temporary.path)
        }
        let hash = ContentHash(uncheckedBytes: Data(hasher.finalize()))
        let content = DataContent.content(hash: hash, size: size, inline: nil)
        if try isIntact(hash) { return content }
        let destination = url(for: hash)
        let directory = destination.deletingLastPathComponent()
        let isNew = try Self.makeDirectory(directory)
        guard rename(temporary.path, destination.path) == 0 else {
            throw GraphStoreError.fileSystem(path: destination.path, errno: errno)
        }
        isStored = true
        for directory in isNew ? [directory, root] : [directory] {
            let fd = try Self.open(directory.path, O_RDONLY)
            defer { close(fd) }
            try Self.flush(fd, directory.path)
        }
        return content
    }

    // MARK: Files

    /// Whether the directory is new.
    @discardableResult
    private static func makeDirectory(_ url: URL) throws -> Bool {
        if mkdir(url.path, 0o755) == 0 { return true }
        guard errno == EEXIST else {
            throw GraphStoreError.fileSystem(path: url.path, errno: errno)
        }
        return false
    }

    private static func open(_ path: String, _ flags: Int32) throws -> Int32 {
        let fd = Darwin.open(path, flags | O_CLOEXEC, 0o644)
        guard fd >= 0 else { throw GraphStoreError.fileSystem(path: path, errno: errno) }
        return fd
    }

    private static func read(_ fd: Int32, _ path: String) throws -> Data {
        var piece = Data(count: pieceSize)
        while true {
            let count = piece.withUnsafeMutableBytes { Darwin.read(fd, $0.baseAddress, $0.count) }
            if count >= 0 { return piece.prefix(count) }
            guard errno == EINTR else {
                throw GraphStoreError.fileSystem(path: path, errno: errno)
            }
        }
    }

    private static func write(_ piece: Data, to fd: Int32, _ path: String) throws {
        try piece.withUnsafeBytes { bytes in
            var offset = 0
            while offset < bytes.count {
                let count = Darwin.write(fd, bytes.baseAddress! + offset, bytes.count - offset)
                if count >= 0 {
                    offset += count
                } else if errno != EINTR {
                    throw GraphStoreError.fileSystem(path: path, errno: errno)
                }
            }
        }
    }

    /// `F_FULLFSYNC`, since plain `fsync` doesn't reach stable storage on
    /// Apple platforms; some file systems have only that.
    private static func flush(_ fd: Int32, _ path: String) throws {
        guard fcntl(fd, F_FULLFSYNC) == 0 || fsync(fd) == 0 else {
            throw GraphStoreError.fileSystem(path: path, errno: errno)
        }
    }
}
