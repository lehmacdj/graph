import Foundation
@testable import GraphLogStore
import GraphStore
@testable import GraphSync
import Synchronization
import Testing

/// `ge` checks the same cases (DAL/Log/SyncWarnings.hs).
@Suite struct SyncProblemTests {
    private struct Cases: Decodable {
        var directory: String
        var now: Date
        var cases: [Case]
    }
    private struct Case: Decodable {
        var name: String
        var state: State
        var warnings: [Warning]
    }
    private struct State: Decodable {
        struct Mark: Decodable { var kind: String, since: Date }
        struct Place: Decodable {
            var graph: String
            var endpoint, bucket, prefix: String?
            var place: GraphPlace {
                get throws {
                    GraphPlace(
                        try #require(GraphID(lowercaseHex: graph)),
                        try endpoint.map {
                            SyncRemote(
                                endpoint: $0, bucket: try #require(bucket),
                                prefix: try #require(prefix))
                        })
                }
            }
        }
        var isSynced, runs, isRetired, isConfigured, isBucketKnown: Bool?
        var isJoining, isFirstSyncPending: Bool?
        var place, configured: Place?
        var origin: GraphOrigin?
        var pausedSince: Date?
        var recoveries: [Mark]?
        var unsent: Int
        var clockOffset: Int64?
        var lastErrors: [String]?
        var unreadableEntry: String?
        var failingSince: Date?
        var notices: [String]?
        var invalidChanges: Int?
    }
    private struct Warning: Decodable { var code, kind, ge, app: String }

    @Test func sharedCases() throws {
        let decoder = JSONDecoder()
        decoder.dateDecodingStrategy = .iso8601
        let root = URL(filePath: #filePath).appending(path: "../../../../../shared").standardized
        let all = try decoder.decode(
            Cases.self, from: Data(contentsOf: root.appending(path: "sync-problems.json")))
        #expect(all.cases.count > 10)
        for test in all.cases {
            let given = test.state
            var state = GraphSyncState(nil)
            state.isSynced = given.isSynced ?? true
            state.isRunning = given.runs ?? false
            state.isRetired = given.isRetired ?? false
            state.origin = given.origin
            let isRefused = given.isFirstSyncPending == true
                && given.lastErrors?.contains { $0.contains("graph-already-exists") } == true
            if let recorded = try given.place?.place, let configured = try given.configured?.place {
                state.remoteHasChanged = RemoteHasChanged(
                    directory: URL(filePath: all.directory), recorded: recorded,
                    configured: configured, isSynced: state.isSynced,
                    isJoining: given.isJoining ?? false, needsMerge: state.isRetired || isRefused)
            }
            state.isConfigured = given.isConfigured ?? false
            state.pausedSince = given.pausedSince
            state.recoveries = (given.recoveries ?? []).map {
                RecoveryMark(.init(rawValue: $0.kind), since: $0.since)
            }
            (state.unsent, state.clockOffset) = (given.unsent, given.clockOffset)
            (state.lastErrors, state.notices) = (given.lastErrors ?? [], given.notices ?? [])
            state.unreadableEntry = given.unreadableEntry
            state.isBucketKnown = given.isBucketKnown ?? false
            (state.failingSince, state.invalidChanges) = (given.failingSince, given.invalidChanges ?? 0)
            for advice in [SyncAdvice.ge, .app] {
                let problems = state.problems(
                    of: URL(filePath: all.directory), advice: advice, now: all.now, timeZone: .gmt)
                #expect(problems.map(\.text) == test.warnings.map { advice == .ge ? $0.ge : $0.app },
                    "\(test.name)")
                #expect(problems.map(\.code) == test.warnings.map(\.code), "\(test.name)")
                #expect(problems.map(\.kind.rawValue) == test.warnings.map(\.kind), "\(test.name)")
            }
        }
    }

    /// Each of them is a line in the database.
    @Test func errorsStayApart() async throws {
        let store = try LogStore.create(
            at: temporaryGraphDirectory(), graph: testGraph, options: .test())
        try await store.setLastErrors(["a (x)", "b\nc (y)"])
        #expect(try await store.syncText("last_error") == "a (x)\nb c (y)")
        #expect(try await store.syncState().lastErrors == ["a (x)", "b c (y)"])
        #expect(try await store.syncText("last_error_kinds") == nil)
        try await store.setLastErrors(["a (x)", "b\nc (y)"], kinds: ["upload", "files"])
        #expect(try await store.syncState().lastErrorKinds == ["upload", "files"])
        #expect(try await store.syncState().lastErrors == ["a (x)", "b c (y)"])
        #expect(try await GraphSyncState(of: store, nil).lastError == "a (x); b c (y)")
        try await store.setLastErrors([])
        #expect(try await store.syncText("last_error") == nil)
        #expect(try await store.syncText("last_error_kinds") == nil)
    }

    /// The first error says since when, however it changes, until there is none.
    @Test func failingSince() async throws {
        let time = Mutex<Int64>(1_000)
        let store = try LogStore.create(
            at: temporaryGraphDirectory(), graph: testGraph,
            options: .test(now: { time.withLock { $0 } }))
        func since() async throws -> Int64? { try await store.syncState().failingSince }
        try await store.setLastErrors(["a (x)"])
        time.withLock { $0 = 2_000 }
        try await store.setLastErrors(["a (x)"])
        try await store.setLastErrors(["b (y)", "a (x)"])
        #expect(try await since() == 1_000)
        #expect(try await GraphSyncState(of: store, nil).failingSince
            == Date(timeIntervalSince1970: 1))
        try await store.setLastErrors([])
        #expect(try await since() == nil)
        try await store.setLastErrors(["a (x)"])
        #expect(try await since() == 2_000)
        // What an earlier version recorded has no time.
        try await store.run("DELETE FROM sync_state WHERE key = 'failing_since_ms'")
        time.withLock { $0 = 3_000 }
        try await store.setLastErrors(["a (x)"])
        #expect(try await since() == 3_000)
        // The clock was wrong.
        time.withLock { $0 = 500 }
        try await store.setLastErrors(["a (x)"])
        #expect(try await since() == 500)
        // Being retired is no failure, but that the rejoin fails is.
        time.withLock { $0 = 4_000 }
        try await store.setLastErrors(["b (device-retired)"])
        #expect(try await since() == nil)
        time.withLock { $0 = 5_000 }
        try await store.setLastErrors(["b (device-retired)", "c (z)"])
        #expect(try await since() == 5_000)
        // Nobody may have tried to download files since.
        try await store.setLastErrors(["d (x)"], kinds: ["downloads"])
        #expect(try await since() == nil)
        try await store.setLastErrors(["c (z)", "d (x)"], kinds: ["upload", "downloads"])
        #expect(try await since() == 5_000)
    }

    /// A local graph is incomplete meanwhile too.
    @Test func rebuilding() async throws {
        let store = try LogStore.create(
            at: temporaryGraphDirectory(), graph: testGraph, options: .test())
        #expect(try await GraphSyncState(of: store, nil).summary() == nil)
        try await store.run("INSERT INTO meta (key, value) VALUES ('maintenance', 'rebuilding')")
        #expect(try await GraphSyncState(of: store, nil).summary()
            == "The graph is being rebuilt. It is incomplete until this is done.")
    }

    @Test func inShort() {
        var state = GraphSyncState(nil)
        let now = Date(timeIntervalSince1970: 1_800_000_000)  // 08:00 in UTC
        #expect(state.summary(now: now) == "Not synced yet")
        state.history = HistoryProgress(read: 2, total: 5)
        #expect(state.summary(now: now) == "Reading the history: 2 of 5 segments. The graph is "
            + "incomplete until this is done.")
        state.isRebuilding = true
        for isSynced in [true, false] {
            state.isSynced = isSynced
            #expect(state.summary(now: now)
                == "The graph is being rebuilt. It is incomplete until this is done.")
        }
        state.isRebuilding = false
        #expect(state.summary(now: now) == nil)
        (state.isSynced, state.history) = (true, nil)
        state.lastSynced = now - 30
        state.unsent = 0
        #expect(state.summary(now: now) == "Synced just now")
        state.lastSynced = now - 300
        state.unsent = 1
        #expect(state.summary(now: now) == "1 change to send, synced 5 minutes ago")
        state.isRepairing = true
        #expect(state.summary(now: now)
            == "Repairing the bucket, 1 change to send, synced 5 minutes ago")
        state.isRepairing = false
        state.unsent = 100_000
        #expect(state.summary(now: now) == "At least 100000 changes to send, synced 5 minutes ago")

        func problems() -> [SyncProblem] {
            state.problems(of: URL(filePath: "/g"), advice: .app, now: now, timeZone: .gmt)
        }
        #expect(problems().map(\.short) == ["Syncing isn't set up on this device"])
        state.isConfigured = true
        #expect(problems().map(\.short) == ["Nothing syncs this graph"])
        for (hours, day) in [(1.0, "today, 07:00"), (9, "yesterday, 23:00"), (33, "2027-01-13, 23:00")] {
            state.pausedSince = now - hours * 3600
            #expect(problems().map(\.short) == ["Paused since \(day)"])
        }
        #expect(state.summary(now: now) == "At least 100000 changes to send")
        state.unsent = 0
        #expect(state.summary(now: now) == nil)
        state.isRunning = true
        state.lastErrors = ["Object storage refused GET: Slow down (HTTP 503, SlowDown)"]
        #expect(problems().map(\.short) == ["Object storage isn't available now"])
        state.lastErrors.append(
            "Could not reach object storage for GET: offline (NSURLErrorDomain -1009)")
        #expect(problems().map(\.short) == ["No connection"])
        state.failingSince = now - 86_400
        #expect(problems().map(\.short) == ["No connection for more than a day"])
        #expect(problems().map(\.kind) == [.repair])
        state.failingSince = now - 86_399
        #expect(problems().map(\.kind) == [.waits])
        state.notices = ["retired: x", "file missing: y"]
        #expect(problems().map(\.short) == ["No connection", "A device was retired", "File missing"])
        #expect(GraphSyncState.first(of: problems())?.short == "File missing")
        state.notices = []
        state.lastErrors = ["\(NotAllSent())"]
        #expect(problems().map(\.short) == ["Not everything is sent yet"])
        #expect(problems().map(\.kind) == [.waits])
        state.lastErrors = ["something (x)"]
        state.clockOffset = -31_000
        #expect(problems().prefix(2).map(\.short) == ["This device's clock is 31 s behind", "Syncing failed"])
    }
}
