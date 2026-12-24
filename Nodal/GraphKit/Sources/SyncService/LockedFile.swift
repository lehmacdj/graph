import Darwin
import Foundation
import GraphStore

/// A JSON file that several programs change. Each change is made of what the file holds
/// at that moment, and is on stable storage when `change` returns.
struct LockedFile<Content: Codable & Equatable & Sendable>: Sendable {
    var url: URL
    /// What a missing file stands for.
    var empty: Content
    /// Its permissions.
    var mode: mode_t = 0o644

    func load() throws -> Content {
        do {
            let decoder = JSONDecoder()
            decoder.dateDecodingStrategy = .iso8601
            return try decoder.decode(Content.self, from: Data(contentsOf: url))
        } catch let error as CocoaError where error.code == .fileReadNoSuchFile {
            return empty
        } catch {
            throw ServiceError.file(path: url.path, reason: describe(error))
        }
    }

    @discardableResult
    func change<T>(_ body: (inout Content) throws -> T) throws -> T {
        let directory = url.deletingLastPathComponent()
        let lock = try readable {
            try FileManager.default.createDirectory(
                at: directory, withIntermediateDirectories: true)
            return try LocalFileLock(directory.appending(path: ".\(url.lastPathComponent).lock"))
        }
        defer { withExtendedLifetime(lock) {} }
        let old = try load()
        var new = old
        let result = try body(&new)
        if new == old { return result }
        try readable {
            let encoder = JSONEncoder()
            encoder.dateEncodingStrategy = .iso8601
            encoder.outputFormatting = [.prettyPrinted, .sortedKeys, .withoutEscapingSlashes]
            try DurableFile.write(
                try encoder.encode(new),
                via: directory.appending(path: ".\(url.lastPathComponent)-\(UUID().uuidString)"),
                to: url, flushing: [directory, directory.deletingLastPathComponent()], mode: mode)
        }
        return result
    }

    /// Runs `body`, and names the file in its errors.
    private func readable<T>(_ body: () throws -> T) throws -> T {
        do {
            return try body()
        } catch {
            throw ServiceError.file(path: url.path, reason: describe(error))
        }
    }
}

/// An exclusive `flock`, held as long as this exists. The file stays, since a program
/// may be waiting for it.
private final class LocalFileLock {
    private let fd: Int32

    init(_ url: URL) throws {
        fd = open(url.path, O_RDWR | O_CREAT | O_CLOEXEC, 0o600)
        guard fd >= 0 else { throw GraphStoreError.fileSystem(path: url.path, errno: errno) }
        while flock(fd, LOCK_EX) != 0 {
            guard errno == EINTR else {
                let code = errno
                close(fd)
                throw GraphStoreError.fileSystem(path: url.path, errno: code)
            }
        }
    }

    deinit { close(fd) }
}
