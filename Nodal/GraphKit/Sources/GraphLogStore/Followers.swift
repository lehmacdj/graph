import Dispatch
import Foundation
import GraphStore
import Synchronization

/// Those who follow the changes of a graph, for its store. A stream can end at any time, and so
/// can another program announce a change. Neither may hold the store for what is done then: it
/// could be the last to hold it, and the database would close at a time that nobody waits for.
/// So the streams are here, outside the store's actor, and the look at the database that an
/// announcement asks for runs on the store's queue without the store.
///
/// Nothing is asked of a stream while the lock is held: a stream calls `end` while it holds what
/// a `yield` on another thread waits for.
final class Followers: Sendable {
    private struct State: @unchecked Sendable {
        /// Until the store ends. It is used on the store's queue only.
        var db: SQLiteConnection?
        var streams: [UUID: AsyncStream<Void>.Continuation] = [:]
        /// While there are streams.
        var otherPrograms: Task<Void, Never>?
        var lastDataVersion: Int64?
    }

    private let state: Mutex<State>
    private let queue: DispatchSerialQueue

    init(_ db: SQLiteConnection, on queue: DispatchSerialQueue) {
        state = Mutex(State(db: db))
        self.queue = queue
    }

    private static func dataVersion(_ db: SQLiteConnection?) -> Int64? {
        try? db?.row("PRAGMA data_version")?.int(0)
    }

    /// To be called on the store's queue.
    func follow() -> AsyncStream<Void> {
        let (stream, continuation) = AsyncStream.makeStream(
            of: Void.self, bufferingPolicy: .bufferingNewest(1))
        let id = UUID()
        continuation.onTermination = { [weak self] _ in self?.end(id) }
        state.withLock { state in
            state.streams[id] = continuation
            if state.otherPrograms == nil {
                state.lastDataVersion = Self.dataVersion(state.db)
                let notifications = DarwinNotification.observe()
                state.otherPrograms = Task { [weak self, queue] in
                    // Each look is awaited, so that the postings that come during one count
                    // as one, as `DarwinNotification` says.
                    for await _ in notifications {
                        await withCheckedContinuation { done in
                            queue.async { [weak self] in
                                self?.lookForOtherChanges()
                                done.resume()
                            }
                        }
                    }
                }
            }
        }
        return stream
    }

    private func end(_ id: UUID) {
        let task = state.withLock { state -> Task<Void, Never>? in
            state.streams[id] = nil
            guard state.streams.isEmpty else { return nil }
            defer { state.otherPrograms = nil }
            return state.otherPrograms
        }
        task?.cancel()
    }

    /// The notification is for every graph, and comes for this store's own changes too. The
    /// data version changes when another connection commits.
    private func lookForOtherChanges() {
        let streams = state.withLock { state -> [AsyncStream<Void>.Continuation] in
            guard let version = Self.dataVersion(state.db), version != state.lastDataVersion
            else { return [] }
            state.lastDataVersion = version
            return Array(state.streams.values)
        }
        for stream in streams { stream.yield() }
    }

    func tell() {
        for stream in state.withLock({ Array($0.streams.values) }) { stream.yield() }
    }

    /// The store ends. A look that is under way ends first, and none uses the connection after
    /// this, so that it closes when the store lets go of it, and not after a look.
    func storeEnds() {
        let (streams, task) = state.withLock { state in
            state.db = nil
            defer { (state.streams, state.otherPrograms) = ([:], nil) }
            return (state.streams, state.otherPrograms)
        }
        task?.cancel()
        for stream in streams.values { stream.finish() }
    }
}
