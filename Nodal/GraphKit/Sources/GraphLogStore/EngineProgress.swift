import Foundation
import GraphStore

/// How far the engine is with something that a program asked for.
public enum EngineProgress<Result: Sendable>: Sendable {
    /// The engine isn't done. It goes on trying if there is a problem.
    case waiting(problem: String?)
    case ended(Result)
}

extension EngineProgress: Equatable where Result: Equatable {}

/// How a wait for the engine ended.
public enum EngineWait<Result: Sendable>: Sendable {
    case ended(Result)
    case noEngine
    /// Nothing has got on for too long. This is what was in the way.
    case tooLong(problem: String)
}

private enum WaitEvent: Equatable {
    case changed, noEngine
    /// - look: after which look the alarm was set.
    case tooLong(look: Int)
}

extension LogStore {
    /// Calls `advance` whenever the graph has changed, until it has ended or there is
    /// no more reason to wait. The news of a change can be late, so it looks once more
    /// before it gives up, and goes on if that look finds something else than the last.
    /// - Parameter patience: an engine tries again 30 seconds after a failure, and
    ///   then after a minute.
    /// - Parameter advance: also returns what is left to do, to be compared. How far a
    ///   repair is counts anyway.
    /// - Parameter sleep: waits for as long as the patience lasts. For tests.
    public static func waitForEngine<Result: Sendable, Left: Equatable>(
        of store: LogStore, patience: Duration,
        sleep: @escaping @Sendable (Duration) async throws -> Void = { try await Task.sleep(for: $0) },
        isolation: isolated (any Actor)? = #isolation,
        _ advance: () async throws -> (EngineProgress<Result>, left: Left)
    ) async throws -> EngineWait<Result> {
        let (events, event) = AsyncStream.makeStream(of: WaitEvent.self)
        let changes = await store.changes()
        let (directory, handOver) = (store.directory, store.options.handOver)
        let watches = [
            Task {
                for await _ in changes { event.yield(.changed) }
            },
            Task {
                try await waitUntilNoEngine(directory, handOver: handOver)
                event.yield(.noEngine)
            },
        ]
        var alarm: Task<Void, any Error>?
        defer {
            for watch in watches { watch.cancel() }
            alarm?.cancel()
        }
        var last: (problem: String?, left: Left, repair: RepairProgress?)?
        var lastNews: (Int64?, EngineActivity) = (nil, EngineActivity())
        var looks = 0
        event.yield(.changed)
        for await next in events {
            // This alarm went off during a later look, after which nothing has had time yet.
            if case .tooLong(let look) = next, look != looks { continue }
            let (progress, left) = try await advance()
            let problem: String?
            switch progress {
            case .ended(let result): return .ended(result)
            case .waiting(let now): problem = now
            }
            if next == .noEngine { return .noEngine }
            let repair = try await store.repairProgress()
            if next == .tooLong(look: looks), let last, last == (problem, left, repair),
                try await !store.isGettingOn(within: patience)
            {
                return .tooLong(
                    problem: problem ?? "The sync service doesn't say what is in its way")
            }
            // An engine that only looks into the bucket and tries again doesn't get on.
            let news = (try await store.syncState().lastLook, try await store.activity())
            defer { lastNews = news }
            if next == .changed, let last, last == (problem, left, repair), news != lastNews {
                continue
            }
            last = (problem, left, repair)
            looks += 1
            alarm?.cancel()
            alarm = Task { [looks] in
                try await sleep(patience)
                event.yield(.tooLong(look: looks))
            }
        }
        throw CancellationError()
    }

    /// The answer to a request for a look, as soon as there is one. Nil if there is none by then, or
    /// if no engine runs any more. Whatever else happens in the graph doesn't prolong the wait.
    public func lookAnswer(
        to request: Int64, by end: ContinuousClock.Instant
    ) async throws -> LookAnswer? {
        let changes = changes()
        try await withThrowingTaskGroup(of: Void.self) { [directory, options] group in
            group.addTask {
                if try await self.lookAnswer(to: request) != nil { return }
                for await _ in changes where try await self.lookAnswer(to: request) != nil { return }
            }
            group.addTask { try await Task.sleep(until: end, clock: .continuous) }
            group.addTask { try await Self.waitUntilNoEngine(directory, handOver: options.handOver) }
            defer { group.cancelAll() }
            try await group.next()
        }
        try Task.checkCancellation()
        return try lookAnswer(to: request)
    }

    private static func waitUntilNoEngine(_ directory: URL, handOver: Duration) async throws {
        repeat {
            try await EngineLock.waitUntilFree(graph: directory)
            // Another one may be about to take over.
            try await Task.sleep(for: handOver)
        } while try EngineLock.isHeld(graph: directory)
    }

    /// Records that a part of an upload or a page of a complete listing got through. It isn't
    /// announced, since that would wake every engine: those that wait look when they are about to
    /// give up.
    public func noteUploadProgress() async throws {
        try await transaction(by: .passing) {
            try tables.setSyncState(SyncStateKey.uploadProgress, options.now())
        }
    }

    /// What counts as progress of the engine beside a change of the graph: a part of a file that
    /// has gone up or arrived within this time, or a page of a complete listing that has. Every
    /// wait for the engine asks this.
    func isGettingOn(within time: Duration) throws -> Bool {
        // The database doesn't show how far the download of a large file is.
        let start = Date(timeIntervalSinceNow: -(time / .seconds(1)))
        if blobs.isReceiving(since: start) { return true }
        guard let last = try read({ try tables.syncState(SyncStateKey.uploadProgress)?.int64 })
        else { return false }
        // The clock can have been set back.
        return 0...Int64(time / .milliseconds(1)) ~= options.now() - last
    }
}
