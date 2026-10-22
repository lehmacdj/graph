import Foundation
import GraphStore
@testable import GraphSync
import Synchronization

/// A monotonic clock that moves only when told to.
final class ManualClock: SyncClock {
    private let instant = Mutex(ContinuousClock.now)

    var now: ContinuousClock.Instant { instant.withLock { $0 } }

    func advance(by duration: Duration) { instant.withLock { $0 += duration } }

    /// Tests drive the engine with `runDueWork()`, not its run loop.
    func sleep(until deadline: ContinuousClock.Instant) async throws {
        try await Task.sleep(for: .seconds(3600))
    }
}

/// A settable wall clock (ms) for stores.
final class ManualTime: Sendable {
    private let millis: Mutex<UInt64>
    init(_ start: UInt64 = 1_760_000_000_000) { millis = Mutex(start) }
    var now: UInt64 { millis.withLock { $0 } }
    func advance(by delta: UInt64) { millis.withLock { $0 += delta } }
}

func temporaryGraphDirectory(_ name: String = "graph") -> URL {
    FileManager.default.temporaryDirectory
        .appending(path: "GraphSyncTests-\(UUID().uuidString)")
        .appending(path: name)
}

/// A NID made from a short readable name (padded with zeros to 12
/// characters), for tests.
func nid(_ name: String) -> String {
    precondition(name.count <= 12)
    return name + String(repeating: "0", count: 12 - name.count)
}

/// An edge between the NIDs made from `s` and `o` (see `nid`).
func edge(_ s: String, _ l: String, _ o: String) -> GraphEdge {
    GraphEdge(source: s.count == 12 ? s : nid(s), label: l, sink: o.count == 12 ? o : nid(o))
}

/// One simulated device: a store and an engine (not running its loop) on a
/// shared remote.
struct Device {
    let store: GraphStore
    let engine: SyncEngine
}

func makeDevices(
    _ count: Int, remote: InMemoryObjectStore, clock: ManualClock = ManualClock(),
    time: ManualTime = ManualTime(), policy: SyncPolicy = SyncPolicy(),
    graph: GraphID = .random(), prefix: String = "graphs"
) async throws -> [Device] {
    var devices: [Device] = []
    for i in 0..<count {
        let store = try await GraphStore.create(
            at: temporaryGraphDirectory("device\(i)"), mode: .synced, graphID: graph,
            options: .init(now: { time.now }))
        let lock = try await EngineLock.tryAcquire(graph: store.directory)!
        let engine = SyncEngine(
            store: store, remote: remote, prefix: prefix, lock: lock, clock: clock,
            policy: policy)
        devices.append(Device(store: store, engine: engine))
    }
    return devices
}

extension SyncEngine {
    /// A pass, then the blob downloads and the uploads of a join's blobs
    /// it started (which run beside the passes).
    func runDueWorkAndBlobTransfers() async {
        await runDueWork()
        await blobTransfersFinished()
    }
}

extension InMemoryObjectStore {
    func segmentKeys() -> [String] { keys.filter { $0.hasSuffix(".seg") } }
    func blobKeys() -> [String] { keys.filter { $0.contains("/blobs/v1/") } }
    func count(_ request: Request) -> Int { requestCounts[request] ?? 0 }
}

/// An in-memory object store with hooks that run around requests: another
/// process acting while the engine waits for object storage, or object
/// storage that is slow on some requests.
final class HookedObjectStore: ObjectStore {
    typealias Hook = @Sendable (String) async throws -> Void

    let inner: InMemoryObjectStore
    /// Runs after a PUT has been stored, before it returns.
    let afterPut = Mutex<Hook?>(nil)
    /// Runs before a GET.
    let beforeGet = Mutex<Hook?>(nil)
    /// Runs before a LIST, with its prefix.
    let beforeList = Mutex<Hook?>(nil)
    /// Changes what a GET returns (data damaged in transit).
    let transformGet = Mutex<(@Sendable (String, Data) -> Data)?>(nil)

    init(_ inner: InMemoryObjectStore = InMemoryObjectStore()) { self.inner = inner }

    func put(_ key: String, data: Data) async throws {
        try await inner.put(key, data: data)
        if let hook = afterPut.withLock({ $0 }) { try await hook(key) }
    }

    func get(_ key: String) async throws -> Data {
        if let hook = beforeGet.withLock({ $0 }) { try await hook(key) }
        let data = try await inner.get(key)
        return transformGet.withLock({ $0 })?(key, data) ?? data
    }

    func head(_ key: String) async throws -> ObjectInfo? { try await inner.head(key) }

    func delete(_ key: String) async throws { try await inner.delete(key) }

    func list(
        prefix: String, delimiter: String?, startAfter: String?,
        continuationToken: String?, maxKeys: Int?
    ) async throws -> ListPage {
        if let hook = beforeList.withLock({ $0 }) { try await hook(prefix) }
        return try await inner.list(
            prefix: prefix, delimiter: delimiter, startAfter: startAfter,
            continuationToken: continuationToken, maxKeys: maxKeys)
    }
}
