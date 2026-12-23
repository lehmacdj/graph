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
