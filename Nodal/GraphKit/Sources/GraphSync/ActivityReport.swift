import GraphLogStore

/// Tells other programs what the engine sends and receives, by the database. That wakes whoever
/// shows it, so it says nothing of what ends within `EngineOptions.activityPause`, and only then
/// again how far it is.
actor ActivityReport {
    private let store: LogStore
    private let pause: @Sendable () async throws -> Void
    private let signals = AsyncStream.makeStream(of: Void.self, bufferingPolicy: .bufferingNewest(1))
    private var nextTry: Int64?
    private var isPauseOver = false

    init(_ store: LogStore, _ options: EngineOptions) {
        (self.store, pause) = (store, options.activityPause)
    }

    /// Files may have begun or ended.
    nonisolated func filesChanged() { signals.continuation.yield() }

    /// - Parameter wait: how long it is until something that failed is tried again. Nil if nothing
    ///   has failed.
    func setNextTry(in wait: Duration?) async throws {
        var time: Int64?
        if let wait { time = try await store.syncState().now + max(0, Int64(wait / .milliseconds(1))) }
        // It is computed anew after each cycle.
        if let time, let nextTry, abs(time - nextTry) < 10_000 { return }
        if time == nextTry { return }
        nextTry = time
        signals.continuation.yield()
    }

    private func endPause() {
        if Task.isCancelled { return }
        isPauseOver = true
        signals.continuation.yield()
    }

    /// Until the task is cancelled.
    /// - Parameter files: what goes up and down at the moment, and what waits.
    func run(_ files: @Sendable () async -> EngineActivity) async {
        var timer: Task<Void, any Error>?
        defer { timer?.cancel() }
        // An engine leaves what it said last, since its end waits for nothing that is only shown.
        // Nobody believes that once its lock is free or its process gone, but this engine can be of
        // the same process. So the first signal comes at once.
        var said: EngineActivity?
        signals.continuation.yield()
        for await _ in signals.stream {
            let now = await files()
            var activity = now
            activity.nextTry = nextTry
            if now.sending == nil, now.receiving == nil {
                timer?.cancel()
                timer = nil
            } else if timer == nil || isPauseOver {
                if timer == nil { (activity.sending, activity.receiving) = (nil, nil) }
                // It can outlast the engine for a moment, and doesn't keep the store then.
                timer = Task { [weak self, pause] in
                    try await pause()
                    await self?.endPause()
                }
            } else {
                (activity.sending, activity.receiving) = (said?.sending, said?.receiving)
            }
            isPauseOver = false
            if activity == said { continue }
            // Otherwise the next signal tries again.
            if (try? await store.setActivity(activity)) != nil { said = activity }
        }
    }
}
