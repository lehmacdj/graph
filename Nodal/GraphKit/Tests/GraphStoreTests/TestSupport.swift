import Foundation
@testable import GraphStore
import Synchronization

/// A settable physical clock for stores under test.
final class ManualTime: Sendable {
    private let millis: Mutex<UInt64>

    init(_ start: UInt64 = 1_760_000_000_000) { millis = Mutex(start) }

    var now: UInt64 { millis.withLock { $0 } }
    func advance(by delta: UInt64) { millis.withLock { $0 += delta } }
    func set(_ value: UInt64) { millis.withLock { $0 = value } }
}

/// A fresh directory under the system temporary directory. Test directories
/// are left for the system to clean up.
func temporaryGraphDirectory(_ name: String = "graph") -> URL {
    FileManager.default.temporaryDirectory
        .appending(path: "GraphKitTests-\(UUID().uuidString)")
        .appending(path: name)
}

/// Creates synced stores for several devices of one graph.
func makeDevices(
    _ count: Int, time: ManualTime = ManualTime(),
    knownActionKinds: Set<UInt64> = GraphAction.allKinds
) async throws -> [GraphStore] {
    let graph = GraphID.random()
    var stores: [GraphStore] = []
    for i in 0..<count {
        stores.append(try await GraphStore.create(
            at: temporaryGraphDirectory("device\(i)"), mode: .synced, graphID: graph,
            options: .init(now: { time.now }, knownActionKinds: knownActionKinds)))
    }
    return stores
}

/// The operations a store has written (all of them while nothing is marked
/// uploaded).
func ownOperations(_ store: GraphStore) async throws -> [Data] {
    try await store.operations(device: store.deviceID, after: 0).map(\.bytes)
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

struct TimedOut: Error {}

/// Waits until `condition` holds, checking every 5 ms for at most 10 s.
func waitUntil(_ condition: () async throws -> Bool) async throws {
    for _ in 0..<2000 {
        if try await condition() { return }
        try await Task.sleep(for: .milliseconds(5))
    }
    throw TimedOut()
}
