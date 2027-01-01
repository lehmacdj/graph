import CryptoKit
import Darwin
import Foundation
import GraphEncryption
import GraphLog
import GraphStore

/// The blob files of a graph, `blobs/<aa>/<hash>`, each named by the SHA-256
/// hash of its content (docs/storage-sync/blobs.md, The local store).
public struct ContentStore: Sendable {
    /// Writers refuse larger content.
    public static let maximumSize: UInt64 = 4 * 1_024 * 1_024 * 1_024
    private static let pieceSize = 1_024 * 1_024

    /// The graph's `blobs` directory.
    public let root: URL
    private let rootPath: String
    /// See `markAsInBucket`.
    var setBackupMark = Self.backupMarkOfIPhone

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

    // MARK: The iPhone's own backup

    /// Leaves a file out of the device's own backup, or takes it in again. Nil on a Mac, where the
    /// same mark would take files out of Time Machine.
    static let backupMarkOfIPhone: (@Sendable (URL, _ isLeftOut: Bool) throws -> Void)? = {
        #if os(iOS) && !targetEnvironment(macCatalyst)
        { file, isLeftOut in
            var (file, values) = (file, URLResourceValues())
            values.isExcludedFromBackup = isLeftOut
            try file.setResourceValues(values)
        }
        #else
        nil
        #endif
    }()

    /// Leaves the blob's file out of the iPhone's own backup, or takes it in again
    /// (docs/storage-sync/rebuilding-and-recovery.md, Backups). The mark is an attribute of
    /// the file, so it goes along with a rename, and a file that takes its place has none.
    /// - Parameter isInBucket: true only if the bucket has just been seen to have it. Throws only
    ///   with false, since a file that can't be left out just makes the backup larger.
    package func markAsInBucket(_ hash: ContentHash, _ isInBucket: Bool) throws {
        guard let setBackupMark, contains(hash) else { return }
        do { try setBackupMark(url(for: hash), isInBucket) } catch where isInBucket {}
    }

    /// Takes every file into the backup again.
    package func markNoneAsInBucket() throws {
        let manager = FileManager.default
        guard setBackupMark != nil, manager.fileExists(atPath: root.path) else { return }
        for folder in try manager.contentsOfDirectory(atPath: root.path) where folder.count == 2 {
            for name in try manager.contentsOfDirectory(atPath: root.appending(path: folder).path) {
                if let hash = ContentHash(hex: name) { try markAsInBucket(hash, false) }
            }
        }
    }

    // MARK: Storing and reading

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

    /// Whether a file has the name of one that isn't whole yet. `ge` calls its own
    /// `blob<number>.tmp`.
    static func isTemporary(_ name: String) -> Bool {
        name.hasPrefix(".tmp-") || name.hasPrefix("blob") && name.hasSuffix(".tmp")
    }

    /// Deletes what is left of programs that were stopped and that nobody has written to since
    /// `date`, as nothing tells whether a program still writes one. Downloads are for
    /// `LogStore.freeDownloads`.
    public func deleteTemporaryFiles(olderThan date: Date) {
        let names = (try? FileManager.default.contentsOfDirectory(atPath: root.path)) ?? []
        for name in names
        where Self.isTemporary(name) && !name.hasPrefix(Self.downloadPrefix) {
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

    private static let downloadPrefix = ".tmp-download-"

    /// Where a large blob arrives. The file holds what is open of it, and its length tells a later
    /// download where to go on.
    /// - Parameter isAnew: whether one before it turned out to have other content. The name keeps
    ///   that, since a program may always be stopped before it has all of a file twice.
    private func download(of hash: ContentHash, isAnew: Bool) -> String {
        root.appending(path: "\(Self.downloadPrefix)\(hash.hex)\(isAnew ? Self.anew : "")").path
    }
    private static let anew = "-anew"

    /// The files of downloads, each with the blob if it is a large one.
    func downloads() -> [(path: String, hash: ContentHash?)] {
        let names = (try? FileManager.default.contentsOfDirectory(atPath: root.path)) ?? []
        return names.filter { $0.hasPrefix(Self.downloadPrefix) }.map {
            let hash = String($0.dropFirst(Self.downloadPrefix.count).prefix(64))
            return (root.appending(path: $0).path, ContentHash(hex: hash))
        }
    }

    /// The length of the file that an earlier download left, for `writer(for:isAnew:)`.
    public func keptDownload(of hash: ContentHash) -> (length: Int, isAnew: Bool)? {
        for isAnew in [true, false] {
            var status = stat()
            if stat(download(of: hash, isAnew: isAnew), &status) == 0 {
                return (Int(status.st_size), isAnew)
            }
        }
        return nil
    }

    public func deleteDownloads(of hash: ContentHash) {
        for isAnew in [true, false] { unlink(download(of: hash, isAnew: isAnew)) }
    }

    /// Takes content that arrives in pieces.
    /// - Parameter isDownload: only for the engine that has the graph's lock.
    public func writer(isDownload: Bool = false) throws -> Writer {
        let prefix = isDownload ? Self.downloadPrefix : ".tmp-"
        let path = root.appending(path: "\(prefix)\(UUID().uuidString)").path
        return try Writer(self, path, isKept: false)
    }

    /// The same for a large blob that arrives in parts, for the same engine. It takes the file that
    /// an earlier one left, and leaves its own: `deleteDownloads` deletes that. Write with
    /// `write(_:at:)`, and call `holds` at the end.
    public func writer(for hash: ContentHash, isAnew: Bool) throws -> Writer {
        try Writer(self, download(of: hash, isAnew: isAnew), isKept: true)
    }

    /// Writes content to a temporary file, which gets its name at the end. If that doesn't come, it
    /// is deleted, unless it is kept. One task at a time may use it.
    public final class Writer: @unchecked Sendable {
        private let store: ContentStore
        private var path: String
        /// Nil once all is written, so that files that wait for others take no descriptors. One
        /// that is kept stays open until it has its name, which locks it against other writers.
        private var file: LocalFile?
        /// Whether it goes with this.
        private var isTemporary: Bool
        private var hasher = SHA256()
        public private(set) var size: UInt64 = 0

        fileprivate init(_ store: ContentStore, _ path: String, isKept: Bool) throws {
            (self.store, self.path, isTemporary) = (store, path, !isKept)
            if try ContentStore.makeDirectory(store.root) {
                try DurableFile.flush([store.root.deletingLastPathComponent()])
            }
            file = try LocalFile(
                path, O_RDWR | O_CREAT | (isKept ? O_EXLOCK | O_NONBLOCK : O_EXCL))
            // Once it is whole, the bucket is known to have it, so its name brings the mark along.
            let url = URL(filePath: path)
            if url.lastPathComponent.hasPrefix(ContentStore.downloadPrefix) {
                try? store.setBackupMark?(url, true)
            }
        }

        deinit { if isTemporary { unlink(path) } }

        public func write(_ piece: Data) throws {
            size += UInt64(piece.count)
            hasher.update(data: piece)
            try file!.write(piece)
        }

        public func write(_ piece: Data, at offset: Int) throws {
            try file!.seek(to: offset)
            try file!.write(piece)
        }

        public func setLength(_ length: Int) throws { try file!.setLength(length) }

        /// Whether the file has this length, and the content with this hash.
        public func holds(_ hash: ContentHash, length: Int) throws -> Bool {
            guard try file!.size() == length else { return false }
            var hasher = SHA256(), offset = 0
            while case let piece = try file!.read(upTo: ContentStore.pieceSize, at: offset),
                !piece.isEmpty
            {
                try Task.checkCancellation()
                hasher.update(data: piece)
                offset += piece.count
            }
            return offset == length && Data(hasher.finalize()) == hash.bytes
        }

        /// Forgets what is there, as its content was wrong.
        public func beginAnew() throws {
            try file!.setLength(0)
            let old = path
            path += ContentStore.anew
            guard Darwin.rename(old, path) == 0 else {
                throw GraphStoreError.fileSystem(path: old, errno: errno)
            }
        }

        /// Call it after the last piece.
        public func sync() throws {
            try file?.sync()
            if isTemporary { file = nil }
        }

        fileprivate func rename(to destination: URL) throws {
            try ContentStore.makeDirectory(destination.deletingLastPathComponent())
            // The open file is the one that has been checked. Another one can be in its place.
            if let file, !file.isAt(path) {
                throw GraphStoreError.fileSystem(path: path, errno: ENOENT)
            }
            guard Darwin.rename(path, destination.path) == 0 else {
                throw GraphStoreError.fileSystem(path: destination.path, errno: errno)
            }
            (isTemporary, file) = (false, nil)
        }

        /// Gives the file the name of its content, unless there is an intact one
        /// already. When this returns, it is on stable storage. Call it once.
        public func finish() throws -> DataContent {
            let hash = ContentHash(uncheckedBytes: Data(hasher.finalize()))
            let isThere = try store.isIntact(hash)
            // The upload of the change that is to name it finds out whether the bucket still has it.
            if isThere { try? store.markAsInBucket(hash, false) }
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
