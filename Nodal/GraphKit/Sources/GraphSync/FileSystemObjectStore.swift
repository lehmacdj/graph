import Darwin
import Foundation
import GraphStore

/// An `ObjectStore` in a local directory, with the semantics of S3: flat
/// keys, atomic immutable-looking puts, idempotent deletes, and
/// ListObjectsV2 listings (prefix, delimiter, start-after, pagination in
/// ascending UTF-8 order). Several processes may share one directory, which
/// lets processes on one machine sync without a network (end-to-end tests,
/// a bucket on a local disk).
///
/// Each object is one file in the bucket directory, named by its key with
/// `%`, `/` and a leading `.` percent-encoded, so every key is representable
/// (including `a` beside `a/b`). A put writes a temporary file (whose name
/// starts with `.`, which no encoded key does) and renames it over the
/// object, so readers see either the old or the new content, never part.
/// Puts and deletes hold an exclusive `flock` on the file `.lock`, so that a
/// conditional put checks and writes in one step. An object's ETag is the
/// inode, size and modification time of its file.
///
/// A listing reads the whole directory: this is for tests and small local
/// buckets, not a replacement for a real service.
public struct FileSystemObjectStore: ObjectStore {
    /// The bucket's directory.
    public let directory: URL
    public let pageSize: Int

    public init(directory: URL, pageSize: Int = 1000) {
        self.directory = directory
        self.pageSize = pageSize
    }

    /// The bucket `bucket` of a `file:` endpoint: the directory
    /// `<endpoint path>/<bucket>`. Nil if the endpoint is not a file URL.
    public init?(endpoint: URL, bucket: String, pageSize: Int = 1000) {
        guard endpoint.isFileURL else { return nil }
        self.init(directory: endpoint.appending(path: bucket), pageSize: pageSize)
    }

    // MARK: Key encoding

    static func fileName(for key: String) -> String {
        var name = ""
        for (i, scalar) in key.unicodeScalars.enumerated() {
            switch scalar {
            case "%": name += "%25"
            case "/": name += "%2F"
            case "." where i == 0: name += "%2E"
            default: name.unicodeScalars.append(scalar)
            }
        }
        return name
    }

    static func key(forFileName name: String) -> String? {
        guard !name.hasPrefix(".") else { return nil }
        return name.removingPercentEncoding
    }

    private func url(for key: String) -> URL {
        directory.appending(path: Self.fileName(for: key), directoryHint: .notDirectory)
    }

    private func fileSystemError(_ url: URL, _ code: Int32 = errno) -> GraphStoreError {
        .fileSystem(path: url.path, errno: code)
    }

    private func info(_ key: String, _ status: stat) -> ObjectInfo {
        let modified = status.st_mtimespec
        return ObjectInfo(
            key: key, size: Int64(status.st_size),
            etag: ETag(rawValue: "\"\(status.st_ino)-\(status.st_size)-"
                + "\(modified.tv_sec).\(modified.tv_nsec)\""),
            lastModified: Date(
                timeIntervalSince1970: Double(modified.tv_sec)
                    + Double(modified.tv_nsec) / 1e9))
    }

    private func info(_ key: String) throws -> ObjectInfo? {
        let url = url(for: key)
        var status = stat()
        guard stat(url.path, &status) == 0 else {
            if errno == ENOENT { return nil }
            throw fileSystemError(url)
        }
        return info(key, status)
    }

    /// Runs `body` while no other process or task writes to the bucket.
    private func locked<T>(_ body: () throws -> T) throws -> T {
        let url = directory.appending(path: ".lock")
        let fd = open(url.path, O_RDWR | O_CREAT | O_CLOEXEC, 0o644)
        guard fd >= 0 else { throw fileSystemError(url) }
        defer {
            // Closing alone may leave it to a process that is just being started.
            flock(fd, LOCK_UN)
            close(fd)
        }
        while flock(fd, LOCK_EX) != 0 {
            guard errno == EINTR else { throw fileSystemError(url) }
        }
        return try body()
    }

    /// Opens an object's file and gives what the file is, so that content and
    /// ETag belong together whatever replaces the object meanwhile; nil if
    /// there is none.
    private func reading<T>(
        _ key: String, _ body: (FileHandle, ObjectInfo) throws -> T
    ) throws -> T? {
        let url = url(for: key)
        let fd = open(url.path, O_RDONLY | O_CLOEXEC)
        guard fd >= 0 else {
            if errno == ENOENT { return nil }
            throw fileSystemError(url)
        }
        let handle = FileHandle(fileDescriptor: fd, closeOnDealloc: true)
        var status = stat()
        guard fstat(fd, &status) == 0 else { throw fileSystemError(url) }
        return try body(handle, info(key, status))
    }

    // MARK: ObjectStore

    public func put(
        _ key: String, _ content: ObjectContent, if condition: WriteCondition,
        onProgress: @escaping @Sendable (Int64) -> Void
    ) async throws -> WriteResult {
        do {
            try FileManager.default.createDirectory(
                at: directory, withIntermediateDirectories: true)
        } catch {
            throw fileSystemError(directory, posixCode(error))
        }
        let data = switch content {
        case .data(let data): data
        case .file(let url): try Data(contentsOf: url, options: .mappedIfSafe)
        }
        return try locked {
            switch condition {
            case .none: break
            case .unchanged(let etag): if try info(key)?.etag != etag { return .refused }
            case .absent: if try info(key) != nil { return .refused }
            }
            // On stable storage before the rename, like any object a put
            // acknowledged.
            try DurableFile.write(
                data, via: directory.appending(path: ".put-\(UUID().uuidString)"),
                to: url(for: key), flushing: [directory])
            guard let written = try info(key) else {
                throw fileSystemError(url(for: key), ENOENT)
            }
            return .written(written.etag)
        }
    }

    public func get(
        _ key: String, unless known: ETag?, limit: Int64?
    ) async throws -> ReadResult {
        try reading(key) { handle, info in
            if info.etag == known { return .unchanged }
            if let limit, info.size > limit { return .tooLarge(info) }
            return .object(StoredObject(
                data: try handle.readToEnd() ?? Data(), etag: info.etag,
                lastModified: info.lastModified))
        } ?? .absent
    }

    public func get(
        _ key: String, range: Range<Int64>, of etag: ETag
    ) async throws -> RangeResult {
        try reading(key) { handle, info in
            guard info.etag == etag else { return .changed }
            guard !range.isEmpty, range.lowerBound >= 0, range.upperBound <= info.size else {
                throw ObjectStoreError.http(
                    status: 416, code: "InvalidRange", message: nil, request: "GET \(key)")
            }
            try handle.seek(toOffset: UInt64(range.lowerBound))
            return .bytes(try handle.read(upToCount: range.count) ?? Data())
        } ?? .absent
    }

    public func head(_ key: String) async throws -> ObjectInfo? { try info(key) }

    public func delete(_ key: String) async throws {
        // Without the bucket there is nothing to delete.
        guard FileManager.default.fileExists(atPath: directory.path) else { return }
        try locked {
            let url = url(for: key)
            guard unlink(url.path) == 0 || errno == ENOENT else { throw fileSystemError(url) }
        }
    }

    public func list(
        prefix: String, delimiter: String?, startAfter: String?,
        continuationToken: String?, maxKeys: Int?
    ) async throws -> ListPage {
        let names: [String]
        do {
            names = try FileManager.default.contentsOfDirectory(atPath: directory.path)
        } catch {
            let code = posixCode(error)
            if code == ENOENT {
                return ListPage(objects: [], commonPrefixes: [], nextContinuationToken: nil)
            }
            throw fileSystemError(directory, code)
        }
        return try ListPage.page(
            of: names.compactMap(Self.key(forFileName:)), prefix: prefix, delimiter: delimiter,
            startAfter: startAfter, continuationToken: continuationToken,
            limit: min(maxKeys ?? pageSize, pageSize), info: { try info($0) })
    }

    private func posixCode(_ error: any Error) -> Int32 {
        let ns = error as NSError
        if let underlying = ns.userInfo[NSUnderlyingErrorKey] as? NSError,
            underlying.domain == NSPOSIXErrorDomain
        {
            return Int32(underlying.code)
        }
        if ns.domain == NSPOSIXErrorDomain { return Int32(ns.code) }
        if ns.domain == NSCocoaErrorDomain,
            ns.code == NSFileReadNoSuchFileError || ns.code == NSFileNoSuchFileError
        {
            return ENOENT
        }
        return Int32(ns.code)
    }
}
