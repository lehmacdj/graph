import Foundation
import GraphEncryption
import GraphLog
import GraphStore
import Testing
@testable import GraphLogStore
@testable import GraphSync

/// Changes that a device can't read or takes for invalid, when it sends them
/// (docs/storage-sync/unknown-and-invalid-operations.md).
@Suite(.removingGraphs) struct UnreadableChangesTests {
    let world = World()

    /// A change with other CBOR than version 1 allows or knows.
    func change(_ device: DeviceID, _ fields: [UInt64: CBOR]) -> Data {
        CBOR.map(
            [
                0: .unsigned(1), 1: .bytes(device.bytes), 3: .unsigned(1_760_000_000_000),
                4: .unsigned(0), 5: .array([]), 7: .bytes(ChangeRandom.random().bytes),
                8: .text("test"), 9: .unsigned(0),
            ].merging(fields) { $1 }
        ).encoded()
    }

    func id(_ change: Data) throws -> ChangeID {
        try #require(try LogOperation.read(ByteSource(change)).id)
    }

    /// Puts them into the device's log, as a copy of its database or a newer program does.
    func send(_ changes: [Data], of device: DeviceID) async throws {
        let positions = UInt64(100)...(99 + UInt64(changes.count))
        let content = LogSegment.encode(
            graph: testGraph, device: device, positions: positions, operations: changes)
        var tagger = testKeys().segmentTagger
        tagger.update(content)
        let name = ObjectName.segment(
            device: device, positions: positions, tag: tagger.tagPrefix)
        try await world.old.bucket.put(
            "\(testGraph.hex)/\(name.path)", .data(testKeys().seal(content, as: name)))
    }

    /// The bucket loses every change, and this device repairs it.
    func repairEmptied(_ machine: Machine) async throws {
        for key in await world.old.bucket.keys where key.contains("/ops/") {
            try await world.old.bucket.delete(key)
        }
        try await machine.store.requestRepair()
        for _ in 0..<5 {
            try await machine.cycle()
            world.clock.advance(by: .seconds(40))
        }
        #expect(try await machine.store.syncState().repair == nil)
    }

    /// Only a device with an older program is left when the bucket loses them.
    @Test func unknownChangesArePassedOn() async throws {
        let device = try await world.synced(testGraph, oldOptions)
        let newer = testDevice(7)
        let changes = [
            change(newer, [0: .unsigned(2), 5: .array([.text("something else")]), 40: .null]),
            change(newer, [5: .array([.map([0: .unsigned(6), 1: .text("a")])])]),
            change(newer, [5: .array([.map([0: .unsigned(3), 9: .unsigned(1)])])]),
            change(newer, [10: .bytes(Data([1, 2]))]),
        ]
        try await send(changes, of: newer)
        try await world.settle([device])
        #expect(try await device.store.count("change WHERE state = 2") == 4)
        try await repairEmptied(device)

        let new = try await world.joined(testGraph, oldOptions)
        for change in changes {
            #expect(try await new.store.change(try id(change)) == change)
        }
        #expect(try await new.store.contents() == device.store.contents())
    }

    /// Of the invalid changes, only those of the device's own id stay behind, until it has
    /// another id. Then nothing tells them from those of others.
    @Test func whichInvalidChangesAreSent() async throws {
        let target = try await world.synced(targetGraph, newOptions, 50)
        let device = try await world.synced(testGraph, oldOptions)
        let own = try await device.store.deviceID(), other = testDevice(7)
        let wrongZone: [UInt64: CBOR] = [9: .unsigned(1_440)]
        let ofACopy = change(own, wrongZone), written = change(own, wrongZone)
        let ofAnother = change(other, wrongZone), ownUnknown = change(own, [10: .null])
        try await send([ofACopy, ownUnknown], of: own)
        try await send([ofAnother], of: other)
        try await world.settle([device])
        // A faulty version of the program took it for good.
        try await device.store.run(
            """
            INSERT INTO change (id, state, not_sent, device, hlc_wall, hlc_counter, length, bytes)
            VALUES (x'\(try id(written).hex)', 3, 1, x'\(own.hex)', 1760000000000, 0,
              \(written.count), x'\(written.map { String(format: "%02x", $0) }.joined())')
            """)
        try await device.addNode()
        let all = try await device.store.changeIDs()
        try await repairEmptied(device)

        let heldBack = Set([try id(ofACopy), try id(written)].map(\.bytes))
        #expect(try await device.store.unsentIDs() == heldBack)
        let new = try await world.joined(testGraph, oldOptions)
        #expect(try await new.store.changeIDs() == all.subtracting(heldBack))
        for change in [ofAnother, ownUnknown] {
            #expect(try await new.store.change(try id(change)) == change)
        }
        let notices = try await device.store.notices().filter { $0.hasPrefix("upload blocked") }
        for change in [ofACopy, written] {
            let name = try id(change).hex
            #expect(notices.contains {
                $0.contains("\(name) isn't syncing: ") && $0.contains("Update the program")
            })
        }

        try await device.leave(into: targetGraph)
        #expect(try await device.store.deviceID() != own)
        try await world.settle([device, target])
        #expect(try await device.store.unsentIDs() == [])
        #expect(try await target.store.changeIDs().isSuperset(of: all))
        for change in [ofACopy, written] {
            #expect(try await target.store.change(try id(change)) == change)
        }
    }

    /// A faulty program held back edits that are right, and may have taken them for invalid here
    /// too. If the updated one went by what that left behind, nobody else would ever get them.
    @Test(arguments: [ChangeState.applied, .invalid]) func changesHeldBackByMistake(
        state: ChangeState
    ) async throws {
        let device = try await world.synced(testGraph, oldOptions)
        let other = try await world.joined(testGraph, oldOptions)
        try await device.addNode()
        let edit = try #require(try await device.store.unsentIDs().first)
        let number = try await device.store.syncState().newestChange
        try await device.store.run(
            "UPDATE change SET state = \(state.rawValue) WHERE n = \(number)")
        let notice = "the change isn't syncing: a wrong check"
        try await device.store.setNotices(.uploadBlocked, [notice])

        let nodes = try await device.store.nodes()

        let updated = try await device.restarted()
        try await world.settle([updated, other])
        #expect(try await updated.store.unsentIDs() == [])
        #expect(try await other.store.changeIDs().contains(edit))
        #expect(try await other.store.nodes() == nodes)
        #expect(try await !updated.store.notices().contains { $0.contains(notice) })
    }

    /// The device has lost the facts of its own edit too, until a rebuild brings them back. The
    /// others still have to get it.
    @Test func rebuildAppliesAnEditHeldBackByMistake() async throws {
        let device = try await world.synced(testGraph, oldOptions)
        let other = try await world.joined(testGraph, oldOptions)
        try await device.addNode()
        let nodes = try await device.store.nodes()
        let edit = try #require(try await device.store.unsentIDs().first)
        let number = try await device.store.syncState().newestChange
        try await device.store.run(
            """
            DELETE FROM edge WHERE change = \(number); DELETE FROM node WHERE change = \(number);
            DELETE FROM data WHERE change = \(number);
            UPDATE change SET state = 4, previous = NULL, hlc_wall = NULL, hlc_counter = NULL
            WHERE n = \(number)
            """)
        #expect(try await device.store.nodes() != nodes)

        let updated = try await device.restarted()
        try await updated.recovery.rebuild()
        #expect(try await updated.store.nodes() == nodes)
        try await world.settle([updated, other])
        #expect(try await updated.store.unsentIDs() == [])
        #expect(try await other.store.changeIDs().contains(edit))
        #expect(try await other.store.contents() == updated.store.contents())
    }
}
