import Foundation
import GraphEncryption
import GraphLog
import GraphStore
import Testing
@testable import GraphLogStore
@testable import GraphSync

/// A download from before a loss, and the repair after it
/// (docs/storage-sync-next/rebuilding-and-recovery.md, The repair; the theorem
/// old_download_undoes_repair in verification/lean/Sync.lean).
@Suite struct LateDownloadTests {
    /// The bucket loses a segment, and the user asks for a repair, after this device has
    /// fetched the segment and before it has stored it. It is the only one that has the
    /// change then.
    @Test(arguments: [1, 4]) func isMarkedByTheRepair(fetches: Int) async throws {
        let test = RepairTests()
        let writer = try await test.device()
        for _ in 0..<3 {
            try await writer.addNode()
            _ = try await writer.engine.completeCycle()
        }
        let segment = try #require(await test.bucket.keys.first { $0.contains("/ops/") })
        let device = try await TestDevice(test.front, test.clock, fetches: fetches)
        let store = device.store
        test.front.after { [front = test.front, bucket = test.bucket] request, key in
            guard request == .get, key == segment else { return }
            front.after(nil)
            #expect(try await store.changeIDs().count < 3)
            try await bucket.delete(segment)
            try await store.requestRepair(of: testRemote)
        }
        #expect(try await test.finish(device).changes == 1)
        #expect(await test.bucket.object(segment) == nil)
        #expect(try await store.changeIDs() == writer.store.changeIDs())
        try await test.expectWhole([device])
    }
}
