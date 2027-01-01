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
    private let rootPath: String

    public init(root: URL) {
        self.root = root
        rootPath = root.path
    }

    public func url(for hash: ContentHash) -> URL {
        root.appending(path: String(hash.hex.prefix(2))).appending(path: hash.hex)
    }

    /// Whether the blob's file is there, or can't be looked for, as in a folder
    /// without permission: it may hold the only copy. Only reading it tells
    /// whether it is intact.
    public func contains(_ hash: ContentHash) -> Bool {
        // Each new engine asks for every file that it pinned, and a URL takes three times as long.
        let name = hash.hex
        return access("\(rootPath)/\(name.prefix(2))/\(name)", F_OK) == 0 || errno != ENOENT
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

    /// The content with the length of its file, if that is here and intact. The size that a
    /// change gives can be wrong, and only the hash decides which file is right. The file, which
    /// can be large, is read only if the two differ.
    func withLengthOfIntactFile(_ content: DataContent) -> DataContent {
        var status = stat()
        guard case .content(let hash, let size, inline: nil) = content,
            stat(url(for: hash).path, &status) == 0, UInt64(status.st_size) != size,
            (try? isIntact(hash)) == true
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

    /// Fails as `store` would if the blob's folder can't be written.
    public func checkFolder(of hash: ContentHash) throws {
        let url = url(for: hash)
        guard access(url.deletingLastPathComponent().path, W_OK | X_OK) == 0 || errno == ENOENT else {
            throw GraphStoreError.fileSystem(path: url.path, errno: errno)
        }
    }

    /// Gives files the names of their contents. Each step is done for all of them before the
    /// next one, so that two full flushes serve them all, however many they are: one before the
    /// first name, and one before the first transaction that may refer to a file.
    /// - Parameter files: without a writer if an intact file was there already. Its name is made
    ///   durable: whoever stored it may have been killed before doing that.
    /// - Returns: why some couldn't be stored. The others are on stable storage.
    public func store(
        _ files: [(hash: ContentHash, writer: Writer?)]
    ) -> [ContentHash: any Error] {
        var failures: [ContentHash: any Error] = [:]
        func forEach(_ step: (ContentHash, Writer?) throws -> Void) {
            for (hash, writer) in files where failures[hash] == nil {
                do { try step(hash, writer) } catch { failures[hash] = error }
            }
        }
        func flushAll() {
            do {
                try LocalFile(root.path, O_RDONLY).flush()
            } catch {
                forEach { _, _ in throw error }
            }
        }
        forEach { try $1?.sync() }
        if files.contains(where: { $0.writer != nil }) { flushAll() }
        forEach { try $1?.rename(to: url(for: $0)) }
        // Also those that were there before: another program can have made one a moment ago.
        let folders = Dictionary(grouping: files.map(\.hash)) {
            url(for: $0).deletingLastPathComponent()
        }
        for (folder, hashes) in folders {
            do {
                try LocalFile(folder.path, O_RDONLY).sync()
            } catch {
                for hash in hashes where failures[hash] == nil { failures[hash] = error }
            }
        }
        flushAll()
        // Another program can have deleted one that was there.
        forEach { hash, _ in
            guard contains(hash) else {
                throw GraphStoreError.fileSystem(path: url(for: hash).path, errno: ENOENT)
            }
        }
        return failures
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

    /// Deletes what is left of programs that were stopped: all downloads, and the other temporary
    /// files that nobody has written to since `date`, as nothing tells whether a program still
    /// writes one. `ge` calls its own `blob<number>.tmp`. Only for an engine that has begun no
    /// download: no other program downloads while it has its lock.
    public func deleteTemporaryFiles(olderThan date: Date) {
        let names = (try? FileManager.default.contentsOfDirectory(atPath: root.path)) ?? []
        for name in names
        where name.hasPrefix(".tmp-") || name.hasPrefix("blob") && name.hasSuffix(".tmp") {
            let path = root.appending(path: name).path
            var status = stat()
            guard lstat(path, &status) == 0, status.st_mode & S_IFMT == S_IFREG,
                name.hasPrefix(Self.downloadPrefix)
                    || TimeInterval(status.st_mtimespec.tv_sec) < date.timeIntervalSince1970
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

    private static let downloadPrefix = ".tmp-download-"

    /// Takes content that arrives in pieces.
    /// - Parameter isDownload: only for the engine that has the graph's lock.
    public func writer(isDownload: Bool = false) throws -> Writer {
        try Writer(self, prefix: isDownload ? Self.downloadPrefix : ".tmp-")
    }

    /// Writes content to a temporary file, which gets its name at the end and
    /// is deleted if that doesn't come. One task at a time may use it.
    public final class Writer: @unchecked Sendable {
        private let store: ContentStore
        private let path: String
        /// Nil once all is written, so that files that wait for others take no descriptors.
        private var file: LocalFile?
        private var isStored = false
        private var hasher = SHA256()
        public private(set) var size: UInt64 = 0

        fileprivate init(_ store: ContentStore, prefix: String) throws {
            self.store = store
            if try ContentStore.makeDirectory(store.root) {
                try DurableFile.flush([store.root.deletingLastPathComponent()])
            }
            path = store.root.appending(path: "\(prefix)\(UUID().uuidString)").path
            file = try LocalFile(path, O_WRONLY | O_CREAT | O_EXCL)
        }

        deinit { if !isStored { unlink(path) } }

        public func write(_ piece: Data) throws {
            size += UInt64(piece.count)
            hasher.update(data: piece)
            try file!.write(piece)
        }

        /// Call it after the last piece.
        public func sync() throws {
            try file?.sync()
            file = nil
        }

        fileprivate func rename(to destination: URL) throws {
            try ContentStore.makeDirectory(destination.deletingLastPathComponent())
            guard Darwin.rename(path, destination.path) == 0 else {
                throw GraphStoreError.fileSystem(path: destination.path, errno: errno)
            }
            isStored = true
        }

        /// Gives the file the name of its content, unless there is an intact one
        /// already. When this returns, it is on stable storage. Call it once.
        public func finish() throws -> DataContent {
            let hash = ContentHash(uncheckedBytes: Data(hasher.finalize()))
            let isThere = try store.isIntact(hash)
            if let error = store.store([(hash, isThere ? nil : self)])[hash] { throw error }
            return .content(hash: hash, size: size, inline: nil)
        }
    }

    // MARK: Files

    /// - Returns: whether it wasn't there.
    @discardableResult
    static func makeDirectory(_ url: URL) throws -> Bool {
        if mkdir(url.path, 0o755) == 0 { return true }
        guard errno == EEXIST else {
            throw GraphStoreError.fileSystem(path: url.path, errno: errno)
        }
        return false
    }
}
