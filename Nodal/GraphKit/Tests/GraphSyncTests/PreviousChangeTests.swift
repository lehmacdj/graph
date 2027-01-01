import Foundation
import GraphEncryption
import GraphLog
import GraphStore
import Testing
@testable import GraphLogStore
@testable import GraphSync

extension LogStore {
    /// The change with the highest number.
    fileprivate func newest() throws -> (id: ChangeID, device: DeviceID, previous: ChangeID?) {
        let n = try db.row("SELECT max(n) FROM change")!.int(0)
        guard case .valid(let id, let header) = try readChange(n).1 else { throw Stopped() }
        return (id, header.device, header.previous)
    }
}

/// The chain of changes, by which a loss is noticed
/// (docs/storage-sync/operations.md, The fields).
@Suite(.removingGraphs) struct PreviousChangeTests {
    enum NewID: CaseIterable { case add, rejoin, merge }

    /// It belongs to the database, and not to the device id. A copy goes on from the same
    /// change.
    @Test(arguments: NewID.allCases) func goesOnUnderANewID(_ way: NewID) async throws {
        let world = World()
        let machine: Machine
        if way == .add {
            machine = try await world.local()
        } else {
            machine = try await world.synced(testGraph, oldOptions)
        }
        let last = try await machine.store.newest()
        switch way {
        case .add: try await machine.add(to: oldOptions)
        case .rejoin: try await machine.perform(.rejoin)
        case .merge:
            _ = try await world.synced(targetGraph, newOptions, 50)
            try await machine.leave(into: targetGraph)
        }
        let copy = try machine.copied()
        for store in [machine.store, copy.store] {
            try await store.write { _ = try $0.createNode() }
            let next = try await store.newest()
            #expect(next.device != last.device)
            #expect(next.previous == last.id)
        }
    }
}
