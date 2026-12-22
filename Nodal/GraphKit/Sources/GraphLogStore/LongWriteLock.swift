import Darwin
import Foundation
import GraphStore

/// The exclusive `flock` on `long-write.lock` that a long write transaction
/// holds, so that waiting writers know to wait on
/// (docs/storage-sync-next/writing-and-applying-changes.md, Waiting writers).
/// Dropping it lets the lock go.
final class LongWriteLock {
    static let fileName = "long-write.lock"
    private let fd: Int32

    /// Only for the holder of the database's write lock: the file can then
    /// be held only by waiting writers, for an instant.
    init(directory: URL) throws {
        fd = try Self.open(directory)
        guard Self.lock(fd, LOCK_EX) else {
            let code = errno
            close(fd)
            throw GraphStoreError.fileSystem(path: Self.path(directory), errno: code)
        }
    }

    deinit { close(fd) }

    private static func path(_ directory: URL) -> String {
        directory.appending(path: fileName).path
    }

    private static func open(_ directory: URL) throws -> Int32 {
        let fd = Darwin.open(path(directory), O_RDWR | O_CREAT | O_CLOEXEC, 0o644)
        guard fd >= 0 else {
            throw GraphStoreError.fileSystem(path: path(directory), errno: errno)
        }
        return fd
    }

    private static func lock(_ fd: Int32, _ operation: Int32) -> Bool {
        while flock(fd, operation) != 0 {
            if errno != EINTR { return false }
        }
        return true
    }

    /// Whether a long write is running.
    static func isHeld(in directory: URL) throws -> Bool {
        let fd = try open(directory)
        defer { close(fd) }
        return !lock(fd, LOCK_SH | LOCK_NB)
    }

    /// Returns when no long write is running, or throws when the task is
    /// cancelled. The blocking `flock` has a thread of its own, which goes on
    /// after a cancellation until it gets the lock.
    static func waitUntilFree(in directory: URL) async throws {
        let fd = try open(directory)
        let (finished, continuation) = AsyncStream.makeStream(of: Void.self)
        Thread.detachNewThread {
            _ = lock(fd, LOCK_SH)
            close(fd)
            continuation.finish()
        }
        for await _ in finished {}
        try Task.checkCancellation()
    }
}
