import Darwin
import Foundation
import Synchronization

/// The exclusive `flock` on `<graph>/sync.lock` that elects the one process
/// running the sync engine for a database (or, for an instant, a shared one
/// that tests whether an engine runs). Released when this value is released
/// (or the process exits).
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
    /// holds it; nil if it is held. A lock held for an instant is waited
    /// for: another process may be checking whether an engine runs
    /// (`isHeld`), which takes a shared lock for an instant.
    public static func tryAcquire(graph directory: URL) async throws(GraphStoreError)
        -> EngineLock?
    {
        try await tryAcquire(graph: directory) { try? await Task.sleep(for: .milliseconds(1)) }
    }

    /// The same, running `pause` between attempts.
    static func tryAcquire(
        graph directory: URL, pause: () async -> Void
    ) async throws(GraphStoreError) -> EngineLock? {
        for _ in 0..<probeRetries {
            if let lock = try take(graph: directory, LOCK_EX) { return lock }
            await pause()
        }
        return try take(graph: directory, LOCK_EX)
    }

    /// How many times `tryAcquire` tries again, a millisecond apart, before
    /// it takes the lock to be held by an engine.
    static let probeRetries = 20

    /// Takes the lock without blocking, exclusive or shared (`operation`);
    /// nil if a conflicting lock is held.
    static func take(
        graph directory: URL, _ operation: Int32
    ) throws(GraphStoreError) -> EngineLock? {
        let url = url(forGraph: directory)
        let fd = try open(url)
        if flock(fd, operation | LOCK_NB) == 0 {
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

    /// Waits until the lock is free and takes it, like `acquire`, but stops
    /// waiting when the task is cancelled (throwing `CancellationError`):
    /// for a service that may stop wanting the graph while it waits.
    public static func acquireCancellably(graph directory: URL) async throws -> EngineLock {
        while true {
            try Task.checkCancellation()
            if let lock = try await tryAcquire(graph: directory) { return lock }
            try await waitUntilFree(graph: directory)
        }
    }

    /// The same, giving up after `timeout`: nil then. The news that the lock is free
    /// can be late, so it tries once more before that.
    public static func acquire(
        graph directory: URL, timeout: Duration
    ) async throws -> EngineLock? {
        let lock = try await withThrowingTaskGroup(of: EngineLock?.self) { group in
            group.addTask { try await acquireCancellably(graph: directory) }
            group.addTask {
                try await Task.sleep(for: timeout)
                return nil
            }
            defer { group.cancelAll() }
            return try await group.next() ?? nil
        }
        if let lock { return lock }
        return try await tryAcquire(graph: directory)
    }

    /// Waits until no engine holds the lock (one may take it again at once),
    /// as a client waiting for a blob does to learn that the engine
    /// stopped: a blocking shared `flock` on a dedicated thread, let go as
    /// soon as it is had. One thread per graph waits for every waiter in
    /// this process. A cancelled waiter stops waiting at once, while the
    /// thread waits on, for later waiters, until the engine stops.
    public static func waitUntilFree(graph directory: URL) async throws {
        try await waitUntilFree(url(forGraph: directory))
    }

    /// The same for any file that programs lock with an exclusive `flock`.
    package static func waitUntilFree(_ url: URL) async throws {
        let path = url.standardizedFileURL.path
        let id = freeWaiters.withLock { state in
            state.next += 1
            return state.next
        }
        try await withTaskCancellationHandler {
            try await withCheckedThrowingContinuation { continuation in
                let watches = freeWaiters.withLock { state in
                    let watching = state.waiters[path] != nil
                    state.waiters[path, default: [:]][id] = continuation
                    return !watching
                }
                if watches { Thread.detachNewThread { waitUntilFree(path) } }
                // Cancelled before the waiter was registered.
                if Task.isCancelled { stopWaiting(path, id) }
            }
        } onCancel: {
            stopWaiting(path, id)
        }
    }

    /// The waiters of `waitUntilFree`, by lock file path, and the last
    /// waiter id handed out.
    private static let freeWaiters = Mutex<(
        next: UInt64, waiters: [String: [UInt64: CheckedContinuation<Void, any Error>]]
    )>((0, [:]))

    private static func stopWaiting(_ path: String, _ id: UInt64) {
        freeWaiters.withLock { $0.waiters[path]?.removeValue(forKey: id) }?
            .resume(throwing: CancellationError())
    }

    /// The thread of `waitUntilFree`: takes and lets go a shared lock, then
    /// resumes everyone waiting for the lock at `path` to be free.
    private static func waitUntilFree(_ path: String) {
        var failure: GraphStoreError?
        let fd = Darwin.open(path, O_RDWR | O_CREAT | O_CLOEXEC, 0o644)
        if fd < 0 {
            failure = .fileSystem(path: path, errno: errno)
        } else {
            var rc: Int32
            repeat { rc = flock(fd, LOCK_SH) } while rc != 0 && errno == EINTR
            if rc != 0 { failure = .fileSystem(path: path, errno: errno) }
            // (closing alone may leave it to a process that is just being started)
            flock(fd, LOCK_UN)
            close(fd)
        }
        let waiters = freeWaiters.withLock { $0.waiters.removeValue(forKey: path) } ?? [:]
        for waiter in waiters.values {
            if let failure { waiter.resume(throwing: failure) } else { waiter.resume() }
        }
    }

    /// Whether some process runs the sync engine: tests the lock without
    /// blocking, releasing it at once if it was free. The test takes a
    /// shared lock, so that two tests at once do not take each other for
    /// an engine.
    public static func isHeld(graph directory: URL) throws(GraphStoreError) -> Bool {
        try take(graph: directory, LOCK_SH) == nil
    }
}
