import Foundation
import GraphEncryption
import GraphLogStore
import GraphStore
import Synchronization
import Testing
@testable import GraphSync

extension RemoteGraph {
    /// Every segment of the device's log above the position.
    func segments(
        of device: DeviceID?, above position: UInt64 = 0
    ) async throws -> (segments: [RemoteSegment], otherNames: [String]) {
        var all: (segments: [RemoteSegment], otherNames: [String]) = ([], [])
        try await forEachSegmentPage(of: device, above: position) {
            all.segments += $0
            all.otherNames += $1
        }
        return all
    }
}

extension SyncSetup {
    /// The whole of a join but for the configuration.
    func join(
        _ graph: GraphID, at directory: URL, in bucket: any ObjectStore, code: String? = nil,
        options: LogStore.Options
    ) async throws -> LogStore {
        switch try await checkJoin(graph, at: directory, in: bucket, code: code, options: options) {
        case .device(let store): return store
        case .free(let key):
            return try await create(graph, key: key, at: directory, options: options)
        }
    }
}

let testPlace = GraphPlace(testGraph, testRemote)

extension LogStore {
    /// The step of a move, without an entry.
    func move(to remote: SyncRemote) async throws {
        try await step(to: remote, key: nil)
    }

    /// The same of a merge.
    func merge(into graph: GraphID, at remote: SyncRemote) async throws {
        try await step(to: remote, of: graph, key: testKeys(graph).id)
    }

    private func step(to remote: SyncRemote, of graph: GraphID? = nil, key: KeyID?) async throws {
        let state = try syncState()
        try await go(
            to: remote, of: graph ?? state.graph, key: key, from: state.place, as: state.device)
    }
}

extension LogStore.Options {
    static func test(now: @escaping @Sendable () -> Int64 = systemNow) -> LogStore.Options {
        LogStore.Options(now: now, program: "test")
    }
}

/// The directory of this run's tests, which is removed when the run ends.
private let directoryOfTheRun: URL = {
    atexit { try? FileManager.default.removeItem(at: directoryOfTheRun) }
    return FileManager.default.temporaryDirectory
        .appending(path: "GraphSyncTests-\(UUID().uuidString)")
}()

/// Lets so many test cases run at the same time, in the order in which they ask.
private final class Places: Sendable {
    private let state: Mutex<(free: Int, waiting: [CheckedContinuation<Void, Never>])>

    init(_ count: Int) { state = Mutex((count, [])) }

    func take() async {
        await withCheckedContinuation { place in
            let isFree = state.withLock {
                if $0.free == 0 { $0.waiting.append(place) } else { $0.free -= 1 }
                return $0.waiting.isEmpty
            }
            if isFree { place.resume() }
        }
    }

    func giveBack() {
        state.withLock {
            if $0.waiting.isEmpty { $0.free += 1 } else { $0.waiting.removeFirst().resume() }
        }
    }
}

/// Gives each test a directory of its own, and removes it when the test ends, also if it failed: the
/// graphs of all tests together would fill a disk in memory. What still has a file open there goes on
/// with it. What such a one makes after that goes with the directory of the run.
///
/// Swift Testing starts all test cases at once. Without a limit they have more than 10,240 files open
/// together, and posix_spawn then starts no program. The wait for a place counts towards a time limit.
struct RemovingGraphs: SuiteTrait, TestTrait, TestScoping {
    @TaskLocal fileprivate static var directoryOfTheTest: URL?
    private static let places = Places(200)

    var isRecursive: Bool { true }

    func provideScope(
        for test: Test, testCase: Test.Case?,
        performing function: @Sendable () async throws -> Void
    ) async throws {
        // A suite within a suite brings the trait a second time, and would wait for itself.
        if testCase == nil || Self.directoryOfTheTest != nil { return try await function() }
        await Self.places.take()
        defer { Self.places.giveBack() }
        let directory = directoryOfTheRun.appending(path: UUID().uuidString)
        defer { try? FileManager.default.removeItem(at: directory) }
        try await Self.$directoryOfTheTest.withValue(directory) { try await function() }
    }
}

extension Trait where Self == RemovingGraphs {
    static var removingGraphs: Self { Self() }
}

/// Waits until something holds, in a test with a time limit. How long that takes says nothing
/// (`forHangs`).
func eventually(
    sourceLocation: SourceLocation = #_sourceLocation, _ holds: () async throws -> Bool
) async throws {
    do {
        while try await !holds() { try await Task.sleep(for: .milliseconds(2)) }
    } catch is CancellationError {
        Issue.record("this never held", sourceLocation: sourceLocation)
        throw CancellationError()
    }
}

func temporaryGraphDirectory(_ name: String = "graph") -> URL {
    if RemovingGraphs.directoryOfTheTest == nil {
        Issue.record("nothing removes this directory: the suite needs the trait removingGraphs")
    }
    return (RemovingGraphs.directoryOfTheTest ?? directoryOfTheRun)
        .appending(path: UUID().uuidString).appending(path: name)
}

/// The time of a test, which goes on only when it says so, or when somebody
/// waits.
final class TimeBox: Sendable {
    private let start = ContinuousClock.now
    private let passed = Mutex<Int64>(0)
    private let held = Mutex<Int64?>(nil)

    /// In milliseconds.
    var wall: Int64 { held.withLock { $0 } ?? 1_760_000_000_000 + passed.withLock { $0 } }
    /// From now on, only `now` goes on. For an engine that runs by itself and passes its
    /// waits at once, which would make requests too old. A minute passes first, so that nothing
    /// from before counts as progress for a program that waits.
    func holdWall() {
        advance(by: .seconds(60))
        let time = wall
        held.withLock { $0 = time }
    }
    var now: ContinuousClock.Instant { start + .milliseconds(passed.withLock { $0 }) }

    func advance(by duration: Duration) {
        passed.withLock {
            $0 += duration.components.seconds * 1_000
                + duration.components.attoseconds / 1_000_000_000_000_000
        }
    }
}

func testOptions(
    _ clock: TimeBox, cache: URL = FileManager.default.temporaryDirectory, fetches: Int = 1
) -> EngineOptions {
    var options = EngineOptions(cache: cache, deviceName: { "Mac" }, program: "test")
    options.retries = RetryPolicy(attempts: 2) { _ in }
    (options.fetchesInFlight, options.filesInFlight) = (fetches, fetches)
    options.now = { clock.now }
    options.sleep = { clock.advance(by: $0) }
    return options
}

/// The patience of a program that waits for an engine, without real time: it is over at once after
/// each look.
final class Alarms: Sendable {
    private let count = Mutex(0)
    private let enough: @Sendable () -> Void
    /// More than one, since a look that came meanwhile makes an alarm void.
    private static let most = 10

    /// - Parameter enough: called once the program would have given up, if nothing got on.
    init(_ enough: @escaping @Sendable () -> Void) { self.enough = enough }

    var haveGoneOff: Bool { count.withLock { $0 } >= Self.most }

    func sleep(_ patience: Duration) async throws {
        await Task.yield()
        try Task.checkCancellation()
        if count.withLock({ $0 += 1; return $0 }) == Self.most { enough() }
    }
}

/// A program waits for the engine while each page of a listing takes longer than half of its patience,
/// without real time.
final class SlowPages: Sendable {
    static let patience = Duration.seconds(100)
    private let clock: TimeBox, store: LogStore
    private let count = Shared(0), looks = Shared(0), hasEnded = Shared(false)
    /// When the last page began to get through.
    private let began = Shared<Int64>(0)
    var pages: Int { count.value }
    var isOver: Bool { hasEnded.value }

    init(_ store: LogStore, _ clock: TimeBox) { (self.store, self.clock) = (store, clock) }

    /// To be called before the request for each page. The program looks several times before it comes.
    /// - Parameter isAfterProgress: whether the page before this one counts. It has to be noted first,
    ///   which happens beside the listing.
    func wait(_ time: Duration = .seconds(60), isAfterProgress: Bool = true) async throws {
        while isAfterProgress, pages > 0, !hasEnded.value, try await store.uploadProgress() ?? 0 < began.value {
            try await Task.sleep(for: .milliseconds(1))
        }
        // The patience begins here.
        if pages == 0 { try await store.noteUploadProgress() }
        count.change { $0 += 1 }
        clock.advance(by: time)
        began.change { [clock] in $0 = clock.wall }
        let before = looks.value
        while looks.value < before + 5, !hasEnded.value { try await Task.sleep(for: .milliseconds(1)) }
    }

    /// - Returns: whether the program saw the end. Otherwise it has given up.
    func seesTheEnd(_ isDone: @escaping @Sendable (SyncState) -> Bool) async throws -> Bool {
        defer { hasEnded.change { $0 = true } }
        let wait = try await LogStore.waitForEngine(
            of: store, patience: Self.patience,
            sleep: { [looks, count] _ in
                repeat { try await Task.sleep(for: .milliseconds(1)) } while count.value == 0
                looks.change { $0 += 1 }
            }
        ) { [store] in
            (isDone(try await store.syncState()) ? .ended(()) : .waiting(problem: nil), left: 0)
        }
        if case .ended = wait { return true }
        return false
    }
}

/// Passes requests on to a bucket, and runs hooks around them.
final class HookedStore: ObjectStore {
    typealias Request = InMemoryObjectStore.Request
    typealias Hook = @Sendable (Request, String) async throws -> Void
    /// Gets the key, and what says how many bytes have been sent.
    typealias Sending = @Sendable (String, @Sendable (Int64) -> Void) async throws -> Void

    let bucket: InMemoryObjectStore
    /// Not a tuple, whose closures would be wrapped once more by each access, until
    /// freeing them overflows the stack.
    private struct Hooks { var before: Hook?, after: Hook?, sending: Sending? }
    private let hooks = Mutex(Hooks())
    private let counts = Mutex<[String: Int]>([:])
    /// Objects that are listed, and gone for every other request.
    private let hidden = Mutex<Set<String>>([])

    init(_ bucket: InMemoryObjectStore) { self.bucket = bucket }

    /// The connection is lost for every object with more bytes, which `refused` counts.
    let sizeLimit = Shared(Int.max), refused = Shared(0)

    /// Sizes that the bucket gives instead of the objects' own.
    let sizes = Shared<[String: Int64]>([:])

    /// Whether every page of a listing is its first one again.
    let repeatsPages = Shared(false)

    /// How often each object was fetched whole.
    var gets: [String: Int] { counts.withLock { $0 } }

    func before(_ hook: Hook?) { hooks.withLock { $0.before = hook } }
    func after(_ hook: Hook?) { hooks.withLock { $0.after = hook } }
    /// Runs while an object is written.
    func sending(_ hook: Sending?) { hooks.withLock { $0.sending = hook } }
    func hide(_ key: String?) { hidden.withLock { $0 = Set([key].compactMap(\.self)) } }

    private func perform<T>(
        _ request: Request, _ key: String, _ body: () async throws -> T
    ) async throws -> T {
        let hooks = hooks.withLock { $0 }
        try await hooks.before?(request, key)
        let result = try await body()
        try await hooks.after?(request, key)
        return result
    }

    func put(
        _ key: String, _ content: ObjectContent, if condition: WriteCondition,
        onProgress: @escaping @Sendable (Int64) -> Void
    ) async throws -> WriteResult {
        let sending = hooks.withLock { $0.sending }
        return try await perform(.put, key) {
            try await sending?(key, onProgress)
            if case .data(let data) = content, data.count > sizeLimit.value {
                refused.change { $0 += 1 }
                throw InMemoryObjectStore.Fault(.put).error
            }
            return try await bucket.put(key, content, if: condition)
        }
    }
    func get(_ key: String, unless known: ETag?, limit: Int64?) async throws -> ReadResult {
        counts.withLock { $0[key, default: 0] += 1 }
        return try await perform(.get, key) {
            if hidden.withLock({ $0.contains(key) }) { return .absent }
            return try await bucket.get(key, unless: known, limit: limit)
        }
    }
    func get(_ key: String, range: Range<Int64>, of etag: ETag) async throws -> RangeResult {
        try await perform(.get, key) { try await bucket.get(key, range: range, of: etag) }
    }
    func head(_ key: String) async throws -> ObjectInfo? {
        try await perform(.head, key) { try await bucket.head(key).map(withItsSize) }
    }
    func delete(_ key: String) async throws {
        try await perform(.delete, key) { try await bucket.delete(key) }
    }
    func list(
        prefix: String, delimiter: String?, startAfter: String?, continuationToken: String?,
        maxKeys: Int?
    ) async throws -> ListPage {
        try await perform(.list, prefix) {
            let isEndless = repeatsPages.value
            var page = try await bucket.list(
                prefix: prefix, delimiter: delimiter, startAfter: startAfter,
                continuationToken: isEndless ? nil : continuationToken, maxKeys: maxKeys)
            if isEndless { page.nextContinuationToken = "again" }
            page.objects = page.objects.map(withItsSize)
            return page
        }
    }
    private func withItsSize(_ object: ObjectInfo) -> ObjectInfo {
        var object = object
        object.size = sizes.value[object.key] ?? object.size
        return object
    }
}

/// A value that hooks change.
final class Shared<Value: Sendable>: Sendable {
    private let mutex: Mutex<Value>
    init(_ value: Value) { mutex = Mutex(value) }
    var value: Value { mutex.withLock { $0 } }
    @discardableResult
    func change<T: Sendable>(_ body: @Sendable (inout Value) -> T) -> T {
        mutex.withLock { body(&$0) }
    }
}
