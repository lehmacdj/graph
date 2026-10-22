import Darwin
import Foundation

/// The exclusive `flock` on `<graph>/sync.lock` that elects the one process
/// running the sync engine for a database. Released when this value is
/// released (or the process exits).
public final class EngineLock: Sendable {
    public let url: URL
    private let fd: Int32

    private init(url: URL, fd: Int32) {
        self.url = url
        self.fd = fd
    }

    deinit {
        flock(fd, LOCK_UN)
        close(fd)
    }

    public static func url(forGraph directory: URL) -> URL {
        directory.appending(path: "sync.lock")
    }

    private static func open(_ url: URL) throws(GraphStoreError) -> Int32 {
        let fd = Darwin.open(url.path, O_RDWR | O_CREAT | O_CLOEXEC, 0o644)
        guard fd >= 0 else { throw .fileSystem(path: url.path, errno: errno) }
        return fd
    }

    /// Takes the lock if no other process (or other lock in this process)
    /// holds it; nil if it is held. A lock held only for a few
    /// milliseconds is waited for: another process may be checking whether
    /// an engine runs (`isHeld`), which takes the lock for an instant.
    public static func tryAcquire(graph directory: URL) throws(GraphStoreError) -> EngineLock? {
        for _ in 0..<probeRetries {
            if let lock = try attempt(directory) { return lock }
            usleep(1000)
        }
        return try attempt(directory)
    }

    /// How many times `tryAcquire` tries again, a millisecond apart, before
    /// it takes the lock to be held by an engine.
    static let probeRetries = 20

    private static func attempt(_ directory: URL) throws(GraphStoreError) -> EngineLock? {
        let url = url(forGraph: directory)
        let fd = try open(url)
        if flock(fd, LOCK_EX | LOCK_NB) == 0 {
            return EngineLock(url: url, fd: fd)
        }
        let code = errno
        close(fd)
        guard code == EWOULDBLOCK else { throw .fileSystem(path: url.path, errno: code) }
        return nil
    }

    /// Waits until the lock is free and takes it (the service's behavior).
    /// The blocking `flock` runs on a dedicated thread, not the concurrency
    /// pool. The wait cannot be cancelled: the service waits for the life of
    /// its process.
    public static func acquire(graph directory: URL) async throws -> EngineLock {
        let url = url(forGraph: directory)
        let fd = try open(url)
        return try await withCheckedThrowingContinuation { continuation in
            Thread.detachNewThread {
                while true {
                    if flock(fd, LOCK_EX) == 0 {
                        continuation.resume(returning: EngineLock(url: url, fd: fd))
                        return
                    }
                    if errno != EINTR {
                        let code = errno
                        close(fd)
                        continuation.resume(
                            throwing: GraphStoreError.fileSystem(path: url.path, errno: code))
                        return
                    }
                }
            }
        }
    }

    /// Whether some process runs the sync engine: tests the lock without
    /// blocking, releasing it at once if it was free.
    public static func isHeld(graph directory: URL) throws(GraphStoreError) -> Bool {
        try attempt(directory) == nil
    }
}
