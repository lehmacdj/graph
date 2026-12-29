import Foundation
@testable import GraphStore
import Synchronization
import Testing

@Suite struct EngineLockTests {
    /// A check whether an engine runs takes a shared lock for an instant,
    /// so another check at the same time still finds no engine running.
    @Test func lockProbesDoNotSeeEachOther() async throws {
        let directory = temporaryGraphDirectory()
        try FileManager.default.createDirectory(at: directory, withIntermediateDirectories: true)
        // Another process's probe, caught while it holds its lock.
        let fd = open(EngineLock.url(forGraph: directory).path, O_RDWR | O_CREAT | O_CLOEXEC, 0o644)
        defer { close(fd) }
        #expect(flock(fd, LOCK_SH | LOCK_NB) == 0)
        #expect(try !EngineLock.isHeld(graph: directory))
        flock(fd, LOCK_UN)
        let engine = try #require(try await EngineLock.tryAcquire(graph: directory))
        #expect(try EngineLock.isHeld(graph: directory))
        withExtendedLifetime(engine) {}
    }

    /// An engine starting while a probe holds its shared lock for an
    /// instant tries again, and starts once the probe lets go; a lock that
    /// stays held is reported as held.
    @Test func aLockProbeDoesNotKeepAnEngineFromStarting() async throws {
        let directory = temporaryGraphDirectory()
        try FileManager.default.createDirectory(at: directory, withIntermediateDirectories: true)
        let probe = Mutex(try EngineLock.take(graph: directory, LOCK_SH))
        #expect(probe.withLock { $0 } != nil)
        let pauses = Mutex(0)
        let engine = try await EngineLock.tryAcquire(graph: directory) {
            pauses.withLock { $0 += 1 }
            probe.withLock { $0 = nil }  // the probe lets go
        }
        #expect(engine != nil)
        #expect(pauses.withLock { $0 } == 1)
        let tries = Mutex(0)
        #expect(try await EngineLock.tryAcquire(graph: directory) {
            tries.withLock { $0 += 1 }
        } == nil)
        #expect(tries.withLock { $0 } == EngineLock.probeRetries)
        withExtendedLifetime(engine) {}
    }

    @Test func waitingUntilTheEngineLockIsFree() async throws {
        let directory = temporaryGraphDirectory()
        try FileManager.default.createDirectory(at: directory, withIntermediateDirectories: true)
        let lock = Mutex(try await EngineLock.tryAcquire(graph: directory))
        let cancelled = Task { try await EngineLock.waitUntilFree(graph: directory) }
        let waiting = Task { try await EngineLock.waitUntilFree(graph: directory) }
        cancelled.cancel()
        await #expect(throws: CancellationError.self) { try await cancelled.value }
        lock.withLock { $0 = nil }
        try await waiting.value
        // Free already: at once.
        try await EngineLock.waitUntilFree(graph: directory)
    }

    /// However late it hears that the lock is free, it takes it before it gives up.
    @Test func takesAFreeLockAfterTheTimeout() async throws {
        let directory = temporaryGraphDirectory()
        try FileManager.default.createDirectory(at: directory, withIntermediateDirectories: true)
        for _ in 0..<200 {
            #expect(try await EngineLock.acquire(graph: directory, timeout: .zero) != nil)
        }
        let engine = try await EngineLock.tryAcquire(graph: directory)
        #expect(try await EngineLock.acquire(graph: directory, timeout: .zero) == nil)
        withExtendedLifetime(engine) {}
    }
}
