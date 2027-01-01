import Foundation
import GraphEncryption
import GraphStore
import Testing
@testable import GraphLogStore
@testable import GraphSync

/// Segments that are fetched beside each other are stored together.
@Suite(.removingGraphs) struct SegmentGroupsTests {
    let front = HookedStore(InMemoryObjectStore())
    let remote: RemoteGraph
    let store: LogStore
    let didCommit: Shared<@Sendable () throws -> Void>
    /// What a wait does, which never ends by itself.
    let wait = Shared<@Sendable () async throws -> Void>({ try await Task.sleep(for: .seconds(3_600)) })

    init() throws {
        remote = RemoteGraph(
            store: front, prefix: "", keys: testKeys(), retries: RetryPolicy(attempts: 1) { _ in })
        let hook = Shared<@Sendable () throws -> Void>({})
        didCommit = hook
        var options = LogStore.Options.test()
        options.didCommit = { try hook.value() }
        store = try LogStore.create(
            at: temporaryGraphDirectory(), mode: .synced, graph: testGraph, isJoining: true,
            options: options)
    }

    /// Four at a time, of a log of so many segments with a change each.
    func discovery(of count: Int) async throws -> Discovery {
        for number in 1...count {
            try await remote.putSegment(
                1, from: UInt64(number), [try testOperation(1, UInt32(number))])
        }
        var options = testOptions(TimeBox(), fetches: 4)
        options.sleep = { [wait] _ in try await wait.value() }
        return Discovery(remote: remote, store: store, options: options)
    }

    func read() async throws -> Int { Int(try await store.count("main.segment")) }

    /// How often segments were asked for.
    var gets: Int { front.gets.filter { $0.key.hasSuffix(".seg") }.values.reduce(0, +) }

    /// Refuses segments, as a full disk would.
    func refuse(_ condition: String) async throws {
        try await store.run(
            """
            CREATE TRIGGER refuse BEFORE INSERT ON segment WHEN \(condition)
            BEGIN SELECT RAISE(ABORT, 'refused'); END
            """)
    }

    /// Groups grow up to the limit. The end waits for nothing.
    @Test(.timeLimit(.minutes(5))) func groupsGrow() async throws {
        let discovery = try await discovery(of: 1_600)
        let totals = Shared([0])
        didCommit.change { [store] in
            $0 = {
                let now = try store.assumeIsolated { try Int($0.count("main.segment")) }
                totals.change { if $0.last != now { $0.append(now) } }
            }
        }
        #expect(try await discovery.run() == .init())
        let sizes = zip(totals.value.dropFirst(), totals.value).map { $0 - $1 }
        #expect(sizes.prefix(11) == [1, 2, 4, 8, 16, 32, 64, 128, 256, 512, 512])
        #expect(totals.value.last == 1_600)
    }

    /// Those that are there don't wait for downloads that stall, and a stop loses none.
    @Test(.timeLimit(.minutes(5)), arguments: [false, true])
    func stalledDownloads(isStopped: Bool) async throws {
        let discovery = try await discovery(of: 120)
        let asked = Shared(0), isOver = Shared(false)
        front.before { request, key in
            guard request == .get, key.hasSuffix(".seg") else { return }
            if asked.change({ $0 += 1; return $0 }) > 100 {
                try await Task.sleep(for: .seconds(3_600))
            }
        }
        wait.change {
            $0 = {
                while !isOver.value, !Task.isCancelled {
                    try? await Task.sleep(for: .milliseconds(1))
                }
                // The stop reaches the downloads first.
                if Task.isCancelled {
                    await Task.detached { try? await Task.sleep(for: .milliseconds(300)) }.value
                }
            }
        }
        let run = Task { try await discovery.run() }
        // The last four are asked for once 100 are there.
        while asked.value < 104 { try await Task.sleep(for: .milliseconds(1)) }
        #expect(try await read() == 63)
        if !isStopped {
            isOver.change { $0 = true }
            while try await read() < 100 { try await Task.sleep(for: .milliseconds(1)) }
        }
        run.cancel()
        await #expect(throws: CancellationError.self) { try await run.value }
        #expect(try await read() == 100)
    }

    /// When there are no more to fetch, those that are there wait neither for the last ones
    /// nor for the time.
    @Test(.timeLimit(.minutes(5))) func lastDownloadStalls() async throws {
        let discovery = try await discovery(of: 66)
        let asked = Shared(0)
        front.before { request, key in
            guard request == .get, key.hasSuffix(".seg") else { return }
            if asked.change({ $0 += 1; return $0 }) == 66 {
                try await Task.sleep(for: .seconds(3_600))
            }
        }
        let run = Task { try await discovery.run() }
        while try await read() < 65 { try await Task.sleep(for: .milliseconds(1)) }
        run.cancel()
        await #expect(throws: CancellationError.self) { try await run.value }
    }

    /// Each attempt can take 5 seconds, if another program holds the database. So there are
    /// no more in a row than when each was stored alone.
    @Test(.timeLimit(.minutes(5)), arguments: [0, 63])
    func nothingMoreCanBeStored(after stored: Int) async throws {
        let discovery = try await discovery(of: 300)
        // Not by their positions, since they come in about that order only.
        try await refuse("(SELECT count(*) FROM segment) >= \(stored)")
        let failures = try await discovery.run().failureCount
        #expect(try await read() == stored)
        // The group of 64 that failed counts too.
        #expect(failures == (stored == 0 ? 20 : 19))
        #expect(gets <= 2 * stored + 24)
        try await store.run("DROP TRIGGER refuse")
        _ = try await discovery.run()
        #expect(try await read() == 300)
    }

    /// Those that can't be stored hold up none of those that came with them.
    @Test(.timeLimit(.minutes(5))) func segmentsThatCannotBeStored() async throws {
        let discovery = try await discovery(of: 300)
        try await refuse("NEW.last % 10 = 0")
        #expect(try await discovery.run().failureCount == 30)
        #expect(try await read() == 270)
        #expect(gets == 300)
    }

    /// Downloads that fail between others, while those wait to be stored, don't add up.
    @Test(.timeLimit(.minutes(5))) func downloadsThatFail() async throws {
        let discovery = try await discovery(of: 300)
        let asked = Shared(0)
        front.before { request, key in
            guard request == .get, key.hasSuffix(".seg") else { return }
            if asked.change({ $0 += 1; return $0 }).isMultiple(of: 3) {
                throw InMemoryObjectStore.Fault(.get).error
            }
        }
        #expect(try await discovery.run().failureCount == 100)
        #expect(try await read() == 200)
    }
}
