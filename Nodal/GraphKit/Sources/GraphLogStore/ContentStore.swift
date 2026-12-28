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

    /// Whether the blob's file is there, or can't be looked for, as in a folder
    /// without permission: it may hold the only copy. Only reading it tells
    /// whether it is intact.
    public func contains(_ hash: ContentHash) -> Bool {
        access(url(for: hash).path, F_OK) == 0 || errno != ENOENT
    }

    /// Stores the content. When this returns, the file is complete on stable
    /// storage, so a transaction that refers to it may commit.
    public func store(_ content: Data) throws -> DataContent {
        var rest = content[...]
        return try store(size: content.count) {
            defer { rest = rest.dropFirst(Self.pieceSize) }
            return Data(rest.prefix(Self.pieceSize))
        }
    }

    /// Stores a copy of the file's content, read in pieces.
    public func store(contentsOf file: URL) throws -> DataContent {
        let file = try LocalFile(file.path, O_RDONLY)
        return try store(size: file.size()) { try file.read(upTo: Self.pieceSize) }
    }

    /// The blob's content, checked against its name.
    public func read(_ hash: ContentHash) throws -> Data {
        guard contains(hash) else { throw LogStoreError.blobMissing(hash) }
        let file = try LocalFile(url(for: hash).path, O_RDONLY)
        var content = Data()
        while case let piece = try file.read(upTo: Self.pieceSize), !piece.isEmpty {
            content.append(piece)
        }
        guard ContentHash(of: content) == hash else { throw LogStoreError.blobDamaged(hash) }
        return content
    }

    /// The content with the length of its file, if that is here. The size that a change
    /// gives can be wrong, and only the hash decides which file is right.
    func withLengthOfFile(_ content: DataContent) -> DataContent {
        var status = stat()
        guard case .content(let hash, _, inline: nil) = content,
            stat(url(for: hash).path, &status) == 0
        else { return content }
        return .content(hash: hash, size: UInt64(status.st_size), inline: nil)
    }

    /// Whether the blob's file holds what its name says. One that doesn't
    /// counts as absent. A file or folder that can't be read throws, since the
    /// content may still be there.
    public func isIntact(_ hash: ContentHash) throws -> Bool {
        let file: LocalFile
        do {
            file = try LocalFile(url(for: hash).path, O_RDONLY)
        } catch GraphStoreError.fileSystem(_, ENOENT) {
            return false
        }
        var hasher = SHA256()
        while case let piece = try file.read(upTo: Self.pieceSize), !piece.isEmpty {
            hasher.update(data: piece)
        }
        return Data(hasher.finalize()) == hash.bytes
    }

    /// Whether an intact file is there, which a transaction may then refer to. Its name is made
    /// durable: whoever stored it may have been killed before doing that.
    public func isStored(_ hash: ContentHash) throws -> Bool {
        guard try isIntact(hash) else { return false }
        try flushFolders(of: hash)
        return true
    }

    /// Both, also if the inner one was there before: another program can have made it a moment ago.
    private func flushFolders(of hash: ContentHash) throws {
        for folder in [url(for: hash).deletingLastPathComponent(), root] {
            try LocalFile(folder.path, O_RDONLY).flush()
        }
    }

    /// Refuses content that is too large before it copies any of it, which would take long and
    /// could fill the disk. A file can grow after its size was read, so the copy is checked too.
    private func store(size: Int, _ nextPiece: () throws -> Data) throws -> DataContent {
        try Self.checkSize(UInt64(size))
        let writer = try writer()
        while case let piece = try nextPiece(), !piece.isEmpty {
            try Self.checkSize(writer.size + UInt64(piece.count))
            try writer.write(piece)
        }
        return try writer.finish()
    }

    private static func checkSize(_ bytes: UInt64) throws {
        guard bytes <= maximumSize else { throw LogStoreError.blobTooLarge(bytes: bytes) }
    }

    /// Deletes the temporary files that nobody has written to since `date`:
    /// what is left of programs that were stopped. `ge` calls its own
    /// `blob<number>.tmp`.
    public func deleteTemporaryFiles(olderThan date: Date) {
        let names = (try? FileManager.default.contentsOfDirectory(atPath: root.path)) ?? []
        for name in names
        where name.hasPrefix(".tmp-") || name.hasPrefix("blob") && name.hasSuffix(".tmp") {
            let path = root.appending(path: name).path
            var status = stat()
            guard lstat(path, &status) == 0, status.st_mode & S_IFMT == S_IFREG,
                TimeInterval(status.st_mtimespec.tv_sec) < date.timeIntervalSince1970
            else { continue }
            unlink(path)
        }
    }

    /// Whether a piece of some content has arrived since then that isn't whole yet.
    func isReceiving(since date: Date) -> Bool {
        let files = try? FileManager.default.contentsOfDirectory(
            at: root, includingPropertiesForKeys: [.contentModificationDateKey])
        return files?.contains {
            $0.lastPathComponent.hasPrefix(".tmp-")
                && (try? $0.resourceValues(forKeys: [.contentModificationDateKey]))?
                    .contentModificationDate ?? .distantPast >= date
        } ?? false
    }

    /// Takes content that arrives in pieces.
    public func writer() throws -> Writer { try Writer(self) }

    /// Writes content to a temporary file, which gets its name at the end and
    /// is deleted if that doesn't come.
    public final class Writer {
        private let store: ContentStore
        private let temporary: LocalFile
        private var isStored = false
        private var hasher = SHA256()
        public private(set) var size: UInt64 = 0

        fileprivate init(_ store: ContentStore) throws {
            self.store = store
            try ContentStore.makeDirectory(store.root)
            temporary = try LocalFile(
                store.root.appending(path: ".tmp-\(UUID().uuidString)").path,
                O_WRONLY | O_CREAT | O_EXCL)
        }

        deinit { if !isStored { unlink(temporary.path) } }

        public func write(_ piece: Data) throws {
            size += UInt64(piece.count)
            hasher.update(data: piece)
            try temporary.write(piece)
        }

        /// Gives the file the name of its content, unless there is an intact one
        /// already. When this returns, it is on stable storage. Call it once.
        public func finish() throws -> DataContent {
            try temporary.flush()
            let hash = ContentHash(uncheckedBytes: Data(hasher.finalize()))
            let content = DataContent.content(hash: hash, size: size, inline: nil)
            if try store.isStored(hash) { return content }
            let destination = store.url(for: hash)
            let directory = destination.deletingLastPathComponent()
            try ContentStore.makeDirectory(directory)
            guard rename(temporary.path, destination.path) == 0 else {
                throw GraphStoreError.fileSystem(path: destination.path, errno: errno)
            }
            isStored = true
            try store.flushFolders(of: hash)
            return content
        }
    }

    // MARK: Files

    private static func makeDirectory(_ url: URL) throws {
        guard mkdir(url.path, 0o755) == 0 || errno == EEXIST else {
            throw GraphStoreError.fileSystem(path: url.path, errno: errno)
        }
    }
}
