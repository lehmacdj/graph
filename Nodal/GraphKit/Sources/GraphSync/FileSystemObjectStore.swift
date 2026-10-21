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

    // MARK: ObjectStore

    public func put(_ key: String, data: Data) async throws {
        do {
            try FileManager.default.createDirectory(
                at: directory, withIntermediateDirectories: true)
        } catch {
            throw fileSystemError(directory, posixCode(error))
        }
        let temporary = directory.appending(path: ".put-\(UUID().uuidString)")
        do {
            try data.write(to: temporary)
        } catch {
            throw fileSystemError(temporary, posixCode(error))
        }
        let target = url(for: key)
        guard rename(temporary.path, target.path) == 0 else {
            let code = errno
            unlink(temporary.path)
            throw fileSystemError(target, code)
        }
    }

    public func get(_ key: String) async throws -> Data {
        let url = url(for: key)
        do {
            return try Data(contentsOf: url)
        } catch {
            let code = posixCode(error)
            if code == ENOENT { throw ObjectStoreError.notFound(key: key) }
            throw fileSystemError(url, code)
        }
    }

    public func head(_ key: String) async throws -> ObjectInfo? {
        let url = url(for: key)
        var info = stat()
        guard stat(url.path, &info) == 0 else {
            if errno == ENOENT { return nil }
            throw fileSystemError(url)
        }
        return ObjectInfo(key: key, size: Int64(info.st_size))
    }

    public func delete(_ key: String) async throws {
        let url = url(for: key)
        guard unlink(url.path) == 0 || errno == ENOENT else { throw fileSystemError(url) }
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
        // S3 orders keys by their UTF-8 bytes. The continuation token is the
        // last key or common prefix returned.
        let after = continuationToken ?? startAfter ?? ""
        let keys = names.compactMap(Self.key(forFileName:))
            .filter { $0.utf8.starts(with: prefix.utf8) && Self.utf8Less(after, $0) }
            .sorted(by: Self.utf8Less)
        let limit = min(maxKeys ?? pageSize, pageSize)
        var page = ListPage(objects: [], commonPrefixes: [], nextContinuationToken: nil)
        var lastPrefix: String?
        var lastReturned: String?
        for key in keys {
            let rest = key.dropFirst(prefix.count)
            var common: String?
            if let delimiter, !delimiter.isEmpty, let range = rest.range(of: delimiter) {
                let p = prefix + rest[..<range.upperBound]
                if p == lastPrefix || !Self.utf8Less(after, p) { continue }
                common = p
            }
            if page.objects.count + page.commonPrefixes.count == limit {
                page.nextContinuationToken = lastReturned
                break
            }
            if let common {
                lastPrefix = common
                lastReturned = common
                page.commonPrefixes.append(common)
            } else {
                // The object may have been deleted since the directory was read.
                guard let info = try await head(key) else { continue }
                lastReturned = key
                page.objects.append(info)
            }
        }
        return page
    }

    static func utf8Less(_ a: String, _ b: String) -> Bool {
        a.utf8.lexicographicallyPrecedes(b.utf8)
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
