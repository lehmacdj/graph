import Foundation
@testable import GraphLogStore
import GraphStore
@testable import GraphSync
import Synchronization
import Testing

/// `ge` checks the same cases (DAL/Log/SyncWarnings.hs).
@Suite(.removingGraphs) struct SyncProblemTests {
    private struct Cases: Decodable {
        var directory: String
        var now: Date
        var leastFreeSpace: Int64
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
        var isSynced, runs, isRetired, isConfigured, isBucketKnown, hasLostChanges: Bool?
        var isJoining, isFirstSyncPending, isDiskFull: Bool?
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
        #expect(all.leastFreeSpace == LogStore.leastFreeSpace)
        for test in all.cases {
            let given = test.state
            var state = GraphSyncState(nil)
            state.isSynced = given.isSynced ?? true
            state.isRunning = given.runs ?? false
            state.isRetired = given.isRetired ?? false
            state.origin = given.origin
            state.hasLostChanges = given.hasLostChanges ?? false
            state.isDiskFull = given.isDiskFull ?? false
            let isRefused = given.isFirstSyncPending == true
                && given.lastErrors?.contains { $0.contains("graph-already-exists") } == true
            if let recorded = try given.place?.place, let configured = try given.configured?.place {
                state.remoteHasChanged = RemoteHasChanged(
                    directory: URL(filePath: all.directory), recorded: recorded,
                    configured: configured, isSynced: state.isSynced,
                    isJoining: given.isJoining ?? false, isRetired: state.isRetired,
                    isRefused: isRefused)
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

    /// The shared cases have what the app says on a Mac.
    @Test func startsNoServiceOnIOS() {
        #expect(SyncAdvice.app.serviceStart(hasService: false) == "")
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

    /// The app reads the state after each change of the database, also of the engine's progress.
    @Test func readsTheLogOnlyIfItHasChanged() async throws {
        let store = try LogStore.create(
            at: temporaryGraphDirectory(), mode: .synced, graph: testGraph, options: .test())
        // The last one hasn't come.
        try await store.run(
            """
            WITH RECURSIVE i(n) AS (SELECT 1 UNION ALL SELECT n + 1 FROM i WHERE n < 20000)
            INSERT INTO change (id, state, not_sent)
            SELECT randomblob(16), CASE n WHEN 20000 THEN 0 WHEN 1 THEN 4 ELSE 3 END, 0 FROM i
            """)
        try await store.run(
            "INSERT INTO sync_state (key, value) VALUES ('missing_changes', '[[1,20000]]')")
        try await store.addNotice(.invalidChange, "a change (x)")
        func read() async throws -> (missing: Int, invalid: Int, steps: Int) {
            let before = await store.stepsRun()
            let state = try await GraphSyncState(of: store, nil)
            return (state.missing, state.invalidChanges, await store.stepsRun() - before)
        }
        let first = try await read()
        #expect(first.missing == 19_999 && first.invalid == 1, "\(first)")
        for file in 1...3 {
            try await store.setActivity(EngineActivity(sending: .init(done: file, all: 9)))
            let next = try await read()
            #expect(next.missing == 19_999 && next.invalid == 1 && next.steps < 2_000, "\(next)")
        }
        // It comes, and is invalid.
        try await store.run("UPDATE change SET state = 1 WHERE state = 0")
        #expect(try await read().missing == 20_000)
        try await store.run("UPDATE change SET state = 4 WHERE state = 1")
        #expect(try await read().invalid == 2)
        try await store.run("DELETE FROM sync_state WHERE key IN ('missing_changes', 'notices')")
        let last = try await read()
        #expect(last.missing == 0 && last.invalid == 0, "\(last)")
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
        #expect(try await GraphSyncState(of: store, nil).line([]) == "Not synced")
        try await store.run("INSERT INTO meta (key, value) VALUES ('maintenance', 'rebuilding')")
        #expect(try await GraphSyncState(of: store, nil).line([])
            == "The graph is being rebuilt. It is incomplete until this is done")
    }

    private static let now = Date(timeIntervalSince1970: 1_800_000_000)  // 08:00 in UTC

    private func line(_ change: (inout GraphSyncState) -> Void) -> String {
        var state = GraphSyncState(nil)
        (state.isConfigured, state.isRunning, state.unsent) = (true, true, 0)
        (state.lastSynced, state.lastLook) = (Self.now - 90_000, Self.now - 65)
        change(&state)
        let problems = state.problems(
            of: URL(filePath: "/g"), advice: .app, now: Self.now, timeZone: .gmt)
        return state.line(problems, now: Self.now)
    }

    @Test func saysWhatGoesOnInOneLine() {
        #expect(line { _ in } == "Up to date, 1 minute ago")
        #expect(line { $0.lastLook = Self.now - 59 } == "Up to date, just now")
        #expect(line { $0.lastLook = Self.now - 7_200 } == "Up to date, 2 hours ago")
        #expect(line { $0.lastLook = nil } == "Up to date")
        #expect(line { ($0.lastLook, $0.lastSynced) = (nil, nil) } == "Not synced yet")
        #expect(line { $0.unsent = 1 } == "Sending 1 change")
        #expect(line { $0.unsent = 100_000 } == "Sending at least 100000 changes")
        #expect(line { $0.repair = .reading } == "Repairing the bucket")
        #expect(line { ($0.repair, $0.unsent) = (.reading, 2) }
            == "Repairing the bucket, 2 unsynced changes")
        // The two go by the same count, whoever made it.
        #expect(line { ($0.repair, $0.unsent) = (.sending, 2) } == "Sending 2 changes")
        #expect(line { $0.repair = .sending } == "Repairing the bucket")
        #expect(line { ($0.repair, $0.lastSynced) = (.sending, nil) } == "Up to date, 1 minute ago")
        #expect(line { $0.awaited = .all } == "No other device has sent anything of this graph yet")
        #expect(line { ($0.awaited, $0.isRunning) = (.all, false) } == "Sync isn't running")
        #expect(line { $0.missing = 2 } == "The bucket lacks 2 changes that this device holds")
        #expect(line { ($0.missing, $0.unsent) = (1, 1) } == "Sending 1 change")
        #expect(line { $0.history = HistoryProgress(read: 0) } == "Getting the graph")
        #expect(line { $0.history = HistoryProgress(read: 3, total: 10) }
            == "Getting the graph, 30% read")
        #expect(line { $0.history = HistoryProgress(read: 0, total: 0) } == "Getting the graph")
        #expect(line { $0.isSynced = false } == "Not synced")
        typealias Files = EngineActivity.Files
        let large = Files(done: 0, all: 2, size: .init(done: 120_400_000, all: 800_000_000))
        let small = Files(done: 4, all: 12, size: .init(done: 5_000, all: 90_000))
        #expect(line { ($0.unsent, $0.activity.sending) = (1, large) }
            == "Sending 1 change, 120 of 800 MB")
        #expect(line { ($0.unsent, $0.activity.sending) = (3, small) }
            == "Sending 3 changes, 4 of 12 files")
        // Files that a repair brings back, and that no change waits for.
        #expect(line { $0.activity.sending = small } == "Sending files, 4 of 12 files")
        #expect(line { ($0.repair, $0.activity.sending) = (.reading, large) }
            == "Repairing the bucket, 120 of 800 MB")
        #expect(line { $0.activity.receiving = Files(done: 40, all: 300) }
            == "Receiving files, 40 of 300")
        #expect(line { $0.activity.waitingForWiFi = 1 }
            == "Up to date, 1 minute ago. 1 file waits for Wi-Fi")
        #expect(line { $0.activity.waitingForWiFi = 12 }
            == "Up to date, 1 minute ago. 12 files wait for Wi-Fi")
        #expect(line { $0.activity.waitingForPower = 1 }
            == "Up to date, 1 minute ago. 1 file waits until Low Power Mode is off or this device is plugged in")
        #expect(line { ($0.activity.waitingForWiFi, $0.activity.waitingForPower) = (12, 12) }
            == "Up to date, 1 minute ago. 12 files wait until this device is on Wi-Fi, and "
                + "plugged in or out of Low Power Mode")
        typealias Held = EngineActivity.Held
        let held = Held(changes: 3, files: 1, size: 340_000_000)
        let waits = "3 changes wait for Wi-Fi because of 1 large file (340 MB)"
        #expect(line { ($0.unsent, $0.activity.held) = (3, held) } == waits)
        #expect(line { ($0.unsent, $0.activity.held) = (5, held) } == "Sending 2 changes. \(waits)")
        #expect(line { ($0.unsent, $0.repair, $0.activity.held) = (3, .sending, held) } == waits)
        #expect(line { ($0.unsent, $0.activity.held, $0.activity.waitingForWiFi) = (3, held, 12) }
            == "\(waits). 12 files to download wait for Wi-Fi")
        let ofRepair = Held(changes: 0, files: 2, size: 50_000_000)
        let rest = {
            var held = ofRepair
            held.isRestOfRepair = true
            return held
        }()
        // It doesn't know yet what else the bucket lacks.
        #expect(line { ($0.repair, $0.activity.held) = (.sending, ofRepair) }
            == "Repairing the bucket. 2 large files (50 MB) wait for Wi-Fi")
        #expect(line { ($0.repair, $0.activity.held) = (.sending, rest) }
            == "2 large files (50 MB) wait for Wi-Fi")
        #expect("\(Held(changes: 1_234, files: 1_000, size: 1_500_000_000))"
            == "1,234 changes wait for Wi-Fi because of 1,000 large files (1.5 GB)")
        #expect(held.line(URL(filePath: "/g")) == "\(waits). An import is one change, so all of it waits. "
            + "`ge sync now /g --large-files` sends it now, over any connection")
        #expect(ofRepair.line(URL(filePath: "/g")).hasSuffix(" sends them now, over any connection"))
        #expect(SyncAdvice.app.adapted(Held.advice(URL(filePath: "/my g")), of: URL(filePath: "/my g"))
            == "Files above 20 MB wait for Wi-Fi, and so do the changes that name them. A hotspot and Low "
                + "Data Mode count as mobile data. An import is one change, so all of it waits. “Send over "
                + "mobile data” in the sync settings sends them now, over any connection (waiting-for-wifi)")
        #expect(line { ($0.unsent, $0.activity) = (1, .init(sending: large, receiving: large)) }
            == "Sending 1 change, 120 of 800 MB")
        #expect(EngineActivity.Size(done: 1_250_000, all: 4_000_000).shown == "1.2 of 4.0 MB")
        #expect(EngineActivity.Size(done: 0, all: 12_000_000_000).shown == "0 of 12 GB")
        #expect(line { ($0.isSynced, $0.unreadableEntry) = (false, "x") }
            == "The sync configuration can't be read")
        #expect(line { $0.isRebuilding = true }
            == "The graph is being rebuilt. It is incomplete until this is done")
        #expect(line { ($0.isRebuilding, $0.isRunning) = (true, false) }
            == "Sync isn't running. The graph is being rebuilt. It is incomplete until this is done")
    }

    @Test func saysWhatIsInTheWayInOneLine() {
        let offline = "Could not reach object storage for GET: offline (NSURLErrorDomain -1009)"
        #expect(line { $0.isRunning = false } == "Sync isn't running")
        #expect(line { ($0.isRunning, $0.unsent) = (false, 2) }
            == "Sync isn't running, 2 unsynced changes")
        #expect(line { ($0.isConfigured, $0.isRunning, $0.unsent) = (false, false, 1) }
            == "Syncing isn't set up on this device, 1 unsynced change")
        #expect(line { ($0.isRunning, $0.pausedSince, $0.unsent) = (false, Self.now - 3_600, 2) }
            == "Paused since today, 07:00. 2 unsynced changes")
        #expect(line { ($0.isRetired, $0.unsent) = (true, 2) }
            == "This device is retired, 2 unsynced changes")
        #expect(line { $0.lastErrors = [offline] } == "No connection")
        #expect(line { ($0.lastErrors, $0.unsent) = ([offline], 3) }
            == "No connection, 3 unsynced changes")
        for (seconds, retry) in [
            (240, "retry in 4 minutes"), (181, "retry in 4 minutes"), (61, "retry in 2 minutes"),
            (60, "retry within a minute"), (3_600, "retry in an hour"),
        ] {
            let time = Int64((Self.now.timeIntervalSince1970 + Double(seconds)) * 1_000)
            #expect(line { ($0.lastErrors, $0.unsent, $0.activity.nextTry) = ([offline], 3, time) }
                == "No connection. 3 unsynced changes, \(retry)")
            #expect(line { ($0.lastErrors, $0.activity.nextTry) = ([offline], time) }
                == "No connection, \(retry)")
            #expect(line { $0.activity.nextTry = time } == "Up to date, 1 minute ago")
        }
        #expect(line { ($0.lastErrors, $0.activity.nextTry) = ([offline], 1) } == "No connection")
        #expect(line { ($0.lastErrors, $0.unsent) = (["something (x)"], 100_000) }
            == "Syncing failed, at least 100000 unsynced changes")
        #expect(line { ($0.lastErrors, $0.history) = ([offline], HistoryProgress(read: 1, total: 2)) }
            == "No connection")
        // News keeps nothing from syncing.
        #expect(line { $0.notices = ["retired: x"] } == "Up to date, 1 minute ago")
        #expect(line { $0.notices = ["retired: x", "file missing: y"] } == "File missing")
    }

    /// That the engine has recorded nothing for long isn't taken for a full disk.
    @Test func ordinaryStatesOfAnEngineThatIsQuiet() async throws {
        let space = Shared(LogStore.leastFreeSpace)
        var options = LogStore.Options.test(now: { 1_800_000_000_000 })
        options.availableSpace = { _ in space.value }
        let store = try LogStore.create(
            at: temporaryGraphDirectory(), mode: .synced, graph: testGraph, remote: testRemote,
            options: options)
        let remote = RemoteOptions(endpoint: "https://storage.example", bucket: "test", prefix: "")
        func said(_ entry: ConfiguredGraph) async throws -> [String] {
            let state = try await GraphSyncState(of: store, entry)
            let problems = state.problems(
                of: URL(filePath: "/g"), advice: .app, now: Self.now, timeZone: .gmt)
            return [state.line(problems, now: Self.now)] + problems.map(\.code)
        }
        let entry = ConfiguredGraph(testGraph, remote: remote)
        // An iPhone whose engine doesn't run, however full it is.
        for free in [LogStore.leastFreeSpace, 0] {
            space.change { $0 = free }
            #expect(try await said(entry) == ["Sync isn't running", "sync-service-not-running"])
        }
        var lock = try await EngineLock.tryAcquire(graph: store.directory)
        #expect(lock != nil)
        #expect(try await said(entry) == ["The disk is full", "sync-error"])
        // An engine that ends since the graph is paused.
        let paused = ConfiguredGraph(testGraph, remote: remote, pausedSince: Self.now - 3_600)
        #expect(try await said(paused) == ["Paused since today, 07:00", "graph-paused"])
        space.change { $0 = LogStore.leastFreeSpace }
        // A Mac that slept for three days.
        try await store.recordLook(began: 1_800_000_000_000 - 3 * 86_400_000)
        #expect(try await said(entry) == ["Up to date, 3 days ago"])
        // A big file that arrives slowly.
        try await store.setActivity(EngineActivity(
            receiving: .init(done: 0, all: 1, size: .init(done: 0, all: 9_000_000_000))))
        #expect(try await said(entry) == ["Receiving files, 0.0 of 9.0 GB"])
        // The longest pause after failures.
        try await store.setActivity(EngineActivity(nextTry: 1_800_003_600_000))
        try await store.setLastErrors(["offline (NSURLErrorDomain -1009)"])
        #expect(try await said(entry) == ["No connection, retry in an hour", "sync-error"])
        withExtendedLifetime(lock) {}
        lock = nil
    }

    @Test(arguments: [
        ("full (disk-full, sqlite-error 13: x)", "The disk is full"),
        ("offline (NSURLErrorDomain -1009)", "No connection"),
        ("timeout (NSURLErrorDomain -1001)", "No connection"),
        ("unknown host (NSURLErrorDomain -1003)", "No connection"),
        ("refused (NSURLErrorDomain -1004)", "Bucket offline"),
        ("timeout (HTTP 408, RequestTimeout)", "Bad connection"),
        ("timeout (HTTP 408)", "Bad connection"),
        ("timeout (HTTP 400, RequestTimeout)", "Bad connection"),
        ("wrong (HTTP 400, InvalidRequest)", "Syncing failed"),
        ("slow down (HTTP 429)", "Bucket offline"),
        ("slow down (HTTP 503, SlowDown)", "Bucket offline"),
        ("no access (HTTP 403, AccessDenied)", "Syncing failed"),
        ("untrusted (NSURLErrorDomain -1202)", "Syncing failed"),
        ("\(NotAllSent())", "Not everything is sent yet"),
    ]) func tellsTheConnectionFromTheBucket(error: String, short: String) {
        #expect(line { $0.lastErrors = [error] } == short)
    }

    @Test func inShort() {
        var state = GraphSyncState(nil)
        let now = Self.now
        func problems() -> [SyncProblem] {
            state.problems(of: URL(filePath: "/g"), advice: .app, now: now, timeZone: .gmt)
        }
        #expect(problems().map(\.short) == ["Syncing isn't set up on this device"])
        state.isConfigured = true
        for (hours, day) in [(1.0, "today, 07:00"), (9, "yesterday, 23:00"), (33, "2027-01-13, 23:00")] {
            state.pausedSince = now - hours * 3600
            #expect(problems().map(\.short) == ["Paused since \(day)"])
        }
        state.isRunning = true
        state.lastErrors = ["Object storage refused GET: Slow down (HTTP 503, SlowDown)"]
        #expect(problems().map(\.short) == ["Bucket offline"])
        state.lastErrors.append(
            "Could not reach object storage for GET: offline (NSURLErrorDomain -1009)")
        #expect(problems().map(\.short) == ["No connection"])
        state.failingSince = now - 86_400
        #expect(problems().map(\.short) == ["No connection for more than a day"])
        #expect(problems().map(\.kind) == [.repair])
        state.lastErrors.removeLast()
        #expect(problems().map(\.short) == ["Bucket offline for more than a day"])
        state.failingSince = now - 86_399
        #expect(problems().map(\.kind) == [.waits])
        state.notices = ["retired: x", "file missing: y"]
        #expect(problems().map(\.short) == ["Bucket offline", "A device was retired", "File missing"])
        #expect(problems().map(\.isNews) == [false, true, false])
        #expect(GraphSyncState.first(of: problems())?.short == "File missing")
        state.notices = []
        state.lastErrors = ["\(NotAllSent())"]
        #expect(problems().map(\.kind) == [.waits])
        state.lastErrors = ["something (x)"]
        state.clockOffset = -31_000
        #expect(problems().prefix(2).map(\.short) == ["This device's clock is 31 s behind", "Syncing failed"])
        (state.clockOffset, state.lastErrors) = (nil, ["\(LacksSpace(file: nil, free: 5))"])
        #expect(problems().map(\.short) == ["Too little space for all files"])
        #expect(problems()[0].text.contains(
            "or turn off “Keep all files on this device” in the sync settings. Files that you open"))
    }
}
