import Foundation
import GraphEncryption
import GraphLog
import GraphStore
import Testing
@testable import GraphLogStore
@testable import GraphSync

/// A removal that no device, backup or bucket has any more
/// (docs/storage-sync-next/rebuilding-and-recovery.md, The repair).
@Suite struct LostRemovalTests {
    /// The device that removed something is restored from an older backup, and the bucket
    /// loses the removal, or everything.
    @Test(arguments: [false, true]) func whatItRemovedIsBack(losesAll: Bool) async throws {
        let world = World()
        let writer = try await world.synced(testGraph, oldOptions)
        let removed = try await writer.addFile(9)
        let edge = LogEdge(source: removed, label: removed, sink: .origin)
        try await writer.store.write { try $0.insertEdge(edge) }
        try await writer.cycle()
        let other = try await world.joined(testGraph, oldOptions)
        let backup = try writer.copied(ConfiguredGraph(testGraph, remote: oldOptions))
        let before = Set(await world.old.bucket.keys)

        try await writer.store.write { _ = try $0.deleteNode(removed) }
        try await writer.cycle()
        #expect(try await !writer.store.nodeExists(removed))
        await writer.stopEngine()
        let lost = await world.old.bucket.keys.filter {
            $0.contains("/ops/") && (losesAll || !before.contains($0))
        }
        #expect(losesAll ? lost.count > 1 : lost.count == 1)
        for key in lost { try await world.old.bucket.delete(key) }

        for machine in [other, backup] {
            try await machine.store.requestRepair(of: testRemote)
            try await machine.cycle()
        }
        try await world.settle([other, backup])
        let new = try await world.joined(testGraph, oldOptions)
        let contents = try await new.store.contents()
        for machine in [other, backup, new] {
            #expect(try await machine.store.syncState().repair == nil)
            #expect(try await machine.store.edges(.source, removed) == [edge])
            #expect(try await machine.store.dataVersions(of: removed).count == 1)
            #expect(try await machine.store.contents() == contents)
        }
    }
}
