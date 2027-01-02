import CSQLite
import Foundation
import GraphStore
import GraphSync
import Synchronization
import Testing
@testable import SyncService

/// Notes, for every removal of the `-wal` and the `-shm` of one graph's database, whether the
/// graph's engine lock is held at that moment. SQLite removes them, by their path, when the last
/// connection closes, whenever that is.
///
/// It asks in SQLite's own call and doesn't stop it: SQLite removes the `-shm` while it holds
/// what every other connection of the process waits for when it opens or closes.
private final class CloseWatch: Sendable {
    private typealias Unlink = @convention(c) (UnsafePointer<CChar>?) -> Int32

    private struct Entry { weak var watch: CloseWatch? }

    private static let watches = Mutex<[String: Entry]>([:])
    /// How SQLite removes a file. From the first watch on it asks `remove` instead.
    private static let real: Unlink = {
        let vfs = sqlite3_vfs_find("unix")!
        let real = unsafeBitCast(vfs.pointee.xGetSystemCall(vfs, "unlink"), to: Unlink.self)
        _ = vfs.pointee.xSetSystemCall(
            vfs, "unlink", unsafeBitCast(remove, to: sqlite3_syscall_ptr.self))
        return real
    }()
    private static let remove: Unlink = { path in
        if let path, let watch = watches.withLock({ $0[String(cString: path)]?.watch }) {
            let isHeld = (try? EngineLock.isHeld(graph: watch.directory)) == true
            watch.seen.withLock { $0.append(isHeld) }
        }
        return real(path)
    }

    private let directory: URL
    private let paths: [String]
    private let seen = Mutex<[Bool]>([])

    init(graph directory: URL) {
        self.directory = directory
        paths = ["-wal", "-shm"].map { directory.appending(path: "graph.sqlite3" + $0).path }
        _ = Self.real
        Self.watches.withLock { for path in paths { $0[path] = Entry(watch: self) } }
    }

    deinit { Self.watches.withLock { for path in paths { $0[path] = nil } } }

    /// For each removal so far, whether the lock was held.
    var removals: [Bool] { seen.withLock { $0 } }
}

/// The sync service removes no files of a database without the engine lock of its graph. Whoever
/// has the lock, or has waited for it as a pause does, may move the directory away, and a close
/// that came after that would remove the files of whatever is at the path then.
@Suite struct DatabaseCloseTests {
    private func synced(
        adjust: @escaping @Sendable (inout ServiceContext) -> Void = { _ in }
    ) async throws -> (Mac, directory: URL, CloseWatch) {
        let mac = Mac(adjust: adjust)
        _ = try await mac.create("g")
        #expect(try await mac.run(["add", "g"] + mac.remote).status == 0)
        let directory = URL(filePath: mac.path("g"), directoryHint: .isDirectory)
        return (mac, directory, CloseWatch(graph: directory))
    }

    /// Something holds the service's store of a graph after its engine has ended, as a task does
    /// that nobody waits for. The lock stays held until the database is closed, whenever that is,
    /// and says so to whoever wants the graph meanwhile: a pause, and the service itself when it
    /// is to sync the graph again. The service ends all the same.
    @Test(.timeLimit(.minutes(2))) func keepsTheLockUntilTheDatabaseIsClosed() async throws {
        // What an engine calls after a cycle holds the store that the service has opened.
        let held = Mutex<[@Sendable (SyncEngine.Cycle) async -> Void]>([])
        let (mac, directory, watch) = try await synced {
            $0.lockPatience = .milliseconds(100)
            $0.adjustEngine = { options in held.withLock { $0.append(options.didCycle) } }
        }
        try await mac.whileServing {
            try await eventually("the engine runs") { held.withLock { !$0.isEmpty } }
        }
        #expect(try EngineLock.isHeld(graph: directory))
        let paused = try await mac.run(["pause", "g"])
        #expect(paused.status == 1 && paused.text.contains("(sync-service-busy)"), "\(paused.text)")
        try mac.configuration.change { $0.graphs[0].pausedSince = nil }
        let stores = held.withLock { $0.count }
        try await mac.whileServing {
            try await eventually("the service waits") {
                mac.log.contains("or this one hasn't closed its database yet")
            }
        }
        #expect(held.withLock { $0.count } == stores)
        held.withLock { $0 = [] }
        try await untilEngineLockIsFree(of: directory)
        #expect(!watch.removals.isEmpty && watch.removals.allSatisfy { $0 }, "\(watch.removals)")
    }

    /// Another program has the lock, as a pause does for a moment, and the service gives the graph
    /// up while it waits. It has opened nothing until then that removes files when it closes.
    @Test(.timeLimit(.minutes(2))) func opensNoDatabaseBeforeItHasTheLock() async throws {
        let (mac, directory, watch) = try await synced()
        let lock = try await EngineLock.tryAcquire(graph: directory)
        #expect(lock != nil)
        try await mac.whileServing {
            try await eventually("the service waits") { mac.log.contains("Waiting for ") }
        }
        #expect(watch.removals.isEmpty)
        withExtendedLifetime(lock) {}
    }
}
