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

private enum WaitEvent { case changed, noEngine, tooLong }

extension LogStore {
    /// Calls `advance` whenever the graph has changed, until it has ended or there is
    /// no more reason to wait.
    /// - Parameter patience: an engine tries again 30 seconds after a failure, and
    ///   then after a minute.
    public static func waitForEngine<Result: Sendable>(
        of store: LogStore, patience: Duration,
        isolation: isolated (any Actor)? = #isolation,
        _ advance: () async throws -> EngineProgress<Result>
    ) async throws -> EngineWait<Result> {
        let (events, event) = AsyncStream.makeStream(of: WaitEvent.self)
        let changes = await store.changes()
        let directory = store.directory
        let watches = [
            Task {
                for await _ in changes { event.yield(.changed) }
            },
            Task {
                repeat {
                    try await EngineLock.waitUntilFree(graph: directory)
                    // Another one may be about to take over.
                    try await Task.sleep(for: .seconds(1))
                } while try EngineLock.isHeld(graph: directory)
                event.yield(.noEngine)
            },
        ]
        var alarm: Task<Void, any Error>?
        defer {
            for watch in watches { watch.cancel() }
            alarm?.cancel()
        }
        var problem: String?
        event.yield(.changed)
        for await next in events {
            switch next {
            case .noEngine: return .noEngine
            case .tooLong:
                let start = Date(timeIntervalSinceNow: -(patience / .seconds(1)))
                if !store.isGettingOn(since: start) {
                    return .tooLong(
                        problem: problem ?? "The sync service doesn't say what is in its way")
                }
            case .changed:
                switch try await advance() {
                case .ended(let result): return .ended(result)
                case .waiting(let now): problem = now
                }
            }
            alarm?.cancel()
            alarm = Task {
                try await Task.sleep(for: patience)
                event.yield(.tooLong)
            }
        }
        throw CancellationError()
    }

    /// What counts as progress of the engine beside a change of the graph: every wait for
    /// the engine asks this.
    private nonisolated func isGettingOn(since start: Date) -> Bool {
        // The database doesn't show how far the download of a large file is.
        blobs.isReceiving(since: start)
    }
}
