import Foundation
import GraphLog
import GraphStore
import Testing
@testable import GraphLogStore
@testable import GraphSync

/// Damage takes a change out of the log of a device, and a rebuild gets it from the bucket again
/// (docs/storage-sync/rebuilding-and-recovery.md, Rebuilding).
@Suite(.removingGraphs) struct LostChangeTests {
    let base = RetiringTests()

    enum What: String, CaseIterable { case newest, own, previous, removal, replacedData, newData }

    /// a loses a change that both have.
    func lose(_ what: What, from a: Machine, writtenBy b: Machine) async throws -> ChangeID {
        let writer = what == .own ? a : b
        let node = try await writer.addFile(7)
        var id = try await writer.store.newestID()
        switch what {
        case .newest, .own: break
        case .previous: try await writer.addNode()
        case .replacedData: try await writer.addFile(8, of: node)
        case .newData:
            try await writer.addFile(8, of: node)
            id = try await writer.store.newestID()
        case .removal:
            try await writer.store.write { _ = try $0.deleteNode(node) }
            id = try await writer.store.newestID()
        }
        for machine in [writer, a] { try await machine.cycle() }
        try await a.store.run("DELETE FROM change WHERE id = x'\(id.hex)'")
        return id
    }

    func expectEqual(
        _ a: Machine, _ b: Machine, _ location: SourceLocation = #_sourceLocation
    ) async throws {
        #expect(try await a.store.contents() == b.store.contents(), sourceLocation: location)
        #expect(
            try await a.store.changeIDs() == b.store.changeIDs(), sourceLocation: location)
        await a.stopEngine()
        #expect(try await !a.recovery.rebuild(), sourceLocation: location)
        #expect(try await a.store.contents() == b.store.contents(), sourceLocation: location)
    }

    @Test(arguments: What.allCases, [false, true])
    func comesBack(what: What, isEditedFirst: Bool) async throws {
        let (a, b) = try await base.pair()
        let id = try await lose(what, from: a, writtenBy: b)
        if isEditedFirst, what != .own { try await a.addNode() }
        #expect(try await a.recovery.rebuild())
        #expect(try await a.store.notices().map { $0.prefix(14) } == ["changes lost: "])
        #expect(try await !a.store.changeIDs().contains(id.bytes))
        if isEditedFirst { try await a.addNode() }

        // Nothing says that it is synced until the bucket was read.
        #expect(try await a.store.historyProgress() != nil)
        let device = try await a.store.deviceID()
        #expect(try await a.store.requestOwnRetirement(of: device, isForced: false) != .isAsked)
        if !isEditedFirst { #expect(try await a.store.syncStatus().isEverythingSent) }

        try await a.cycle()
        #expect(try await a.store.changeIDs().contains(id.bytes))
        #expect(try await a.store.historyProgress() == nil)
        try await base.world.settle([a, b])
        #expect(try await a.store.dismissNotices() == 1)
        try await expectEqual(a, b)
    }

    /// The bucket has lost it too, and the other device sends it again. Until a rebuild, what the
    /// change did is back although its removal was applied: to see that when a change arrives
    /// would cost each of them something.
    @Test(arguments: [false, true], [false, true])
    func arrivesAgain(isData: Bool, hasNext: Bool) async throws {
        let (a, b) = try await base.pair()
        let node = try await b.store.write { try $0.createNode() }
        if isData { try await b.addFile(7, of: node) }
        let id = try await b.store.newestID()
        try await b.cycle()
        try await a.cycle()
        let log = "/ops/v1/\(try await b.store.deviceID().hex)/"
        let bucket = base.world.old.bucket
        let segment = try #require(await bucket.keys.last { $0.contains(log) })
        if isData {
            try await a.addFile(8, of: node)
        } else {
            _ = try await a.store.write { try $0.deleteNode(node) }
        }
        try await a.cycle()
        try await b.cycle()
        if hasNext {
            try await b.addNode()
            try await b.cycle()
            try await a.cycle()
        }
        try await a.store.run("DELETE FROM change WHERE id = x'\(id.hex)'")
        try await bucket.delete(segment)
        try await b.store.requestRepair()
        try await base.world.settle([b, a])
        #expect(try await a.store.changeIDs().contains(id.bytes))
        #expect(try await a.store.contents() != b.store.contents())

        await a.stopEngine()
        #expect(try await a.recovery.rebuild())
        #expect(try await a.store.contents() == b.store.contents())
        try await base.world.settle([a, b])
        try await expectEqual(a, b)
    }

    /// The bucket has lost it, and nobody has sent it again yet.
    @Test func isNotInTheBucket() async throws {
        let (a, b) = try await base.pair()
        let id = try await lose(.newest, from: a, writtenBy: b)
        let log = "/ops/v1/\(try await b.store.deviceID().hex)/"
        let bucket = base.world.old.bucket
        try await bucket.delete(try #require(await bucket.keys.last { $0.contains(log) }))
        await a.stopEngine()
        #expect(try await a.recovery.rebuild())
        try await base.world.settle([a])
        #expect(try await a.store.historyProgress() == nil)
        #expect(try await !a.store.changeIDs().contains(id.bytes))
        try await b.store.requestRepair()
        try await base.world.settle([b, a])
        try await expectEqual(a, b)
    }

    /// Only the tables still name the change, so a rebuild refuses. An edit made then gets a
    /// number of its own, so nothing takes it for sent, and what the refusal says keeps it.
    @Test(arguments: [false, true]) func refusal(isEditedFirst: Bool) async throws {
        let (a, b) = try await base.pair()
        _ = try await lose(.newest, from: a, writtenBy: b)
        let number = try await a.store.syncState().newestChange + 1
        try await a.store.run("DELETE FROM segment_change WHERE change = \(number)")
        await a.stopEngine()
        if isEditedFirst { try await a.addNode() }
        await #expect {
            _ = try await a.recovery.rebuild()
        } throws: {
            let text = "\($0)"
            let repair = text.firstRange(of: "`ge sync repair ")?.lowerBound ?? text.endIndex
            return text.hasSuffix("(log-incomplete)") && text[repair...].contains("joined again")
        }
        if !isEditedFirst { try await a.addNode() }
        #expect(try await a.store.syncState().newestChange == number + 1)
        let edit = try await a.store.changeID(number + 1)
        try await a.store.requestRepair()
        for _ in 0..<3 {
            try await a.cycle()
            base.world.clock.advance(by: .seconds(40))
        }
        #expect(try await a.store.syncStatus().unsent == 0)
        let joined = try await base.world.joined(testGraph, oldOptions)
        try await base.world.settle([b, joined])
        #expect(try await joined.store.changeIDs().contains(edit.bytes))
        try await expectEqual(joined, b)
    }

    /// Then nothing says which segment it was in, or that anything of it was here.
    @Test func withTheRowOfItsSegment() async throws {
        let (a, b) = try await base.pair()
        let node = try await b.store.write { try $0.createNode() }
        for machine in [b, a] { try await machine.cycle() }
        try await b.store.write { _ = try $0.deleteNode(node) }
        for machine in [b, a] { try await machine.cycle() }
        let id = try await b.store.newestID()
        try await a.store.run(
            """
            DELETE FROM change WHERE id = x'\(id.hex)';
            DELETE FROM segment_change WHERE change NOT IN (SELECT n FROM change)
            """)
        await a.stopEngine()
        #expect(try await a.recovery.rebuild())
        try await base.world.settle([a, b])
        #expect(try await a.store.changeIDs().contains(id.bytes))
        #expect(try await a.store.notices() == ["changes lost: \(LogStore.lostChanges)"])
        #expect(try await b.store.notices() == [])
        try await expectEqual(a, b)
    }

    /// The rows that name it as one of a segment are left, and the segment is read again.
    @Test func withItsSegment() async throws {
        let (a, b) = try await base.pair()
        _ = try await lose(.newest, from: a, writtenBy: b)
        try await a.store.run(
            """
            DELETE FROM segment WHERE n IN (
              SELECT segment FROM segment_change WHERE change NOT IN (SELECT n FROM change))
            """)
        await a.stopEngine()
        #expect(try await a.recovery.rebuild())
        try await base.world.settle([a, b])
        try await expectEqual(a, b)
    }

    /// No mark says any more that it wasn't sent.
    @Test(arguments: [0, 1]) func ofItsOwnUnsent(editsAfter: Int) async throws {
        let (a, b) = try await base.pair()
        await a.stopEngine()
        try await a.addNode()
        let id = try await a.store.newestID()
        for _ in 0..<editsAfter { try await a.addNode() }
        try await a.store.run("DELETE FROM change WHERE id = x'\(id.hex)'")
        try await base.world.settle([a, b])
        #expect(try await !a.store.syncStatus().isEverythingSent)
        let error = await #expect(throws: LogStoreError.self) {
            try await a.perform(.retireThis(isForced: false))
        }
        #expect(error == .lostChangesMayBeUnsent(a.store.directory))
        #expect("\(try #require(error))".contains("`ge sync rebuild "))
        let outcome = try await a.perform(.retireThis(isForced: true))
        guard case .retiredThis(let left) = outcome else { throw try #require(error) }
        #expect(left.hasLost)
        #expect(outcome.text(of: a.store.directory).contains("(log-incomplete)"))
    }

    /// The refusal says what sets the graph up again, and that is enough.
    @Test func withoutAnEntry() async throws {
        let (a, b) = try await base.pair()
        _ = try await lose(.newest, from: a, writtenBy: b)
        await a.set(nil)
        await #expect {
            _ = try await a.recovery.rebuild()
        } throws: { "\($0)".contains("`ge sync add ") && "\($0)".hasSuffix("(log-incomplete)") }
        try await a.add(to: oldOptions)
        await a.stopEngine()
        #expect(try await a.recovery.rebuild())
        try await base.world.settle([a, b])
        try await expectEqual(a, b)
    }

    /// A retired device can't read the bucket until it has rejoined.
    @Test func retired() async throws {
        let (a, b) = try await base.pair()
        let id = try await lose(.newest, from: a, writtenBy: b)
        try await b.perform(.retire(try await a.id()))
        try await a.cycle()
        await a.stopEngine()
        await #expect {
            _ = try await a.recovery.rebuild()
        } throws: { "\($0)".hasSuffix("(log-incomplete)") }
        try await a.perform(.rejoin)
        await a.stopEngine()
        #expect(try await a.recovery.rebuild())
        try await base.world.settle([a, b])
        #expect(try await a.store.changeIDs().contains(id.bytes))
        try await expectEqual(a, b)
    }

    /// A paused graph stays as it is, and what the refusal names is enough.
    @Test func paused() async throws {
        let (a, b) = try await base.pair()
        _ = try await lose(.newest, from: a, writtenBy: b)
        try await a.recovery.pause()
        await #expect {
            _ = try await a.recovery.rebuild()
        } throws: { "\($0)".contains("`ge sync resume ") && "\($0)".hasSuffix("(log-incomplete)") }
        try await a.recovery.resume()
        #expect(try await a.recovery.rebuild())
        try await base.world.settle([a, b])
        try await expectEqual(a, b)
    }

    /// The bucket that has the change is no longer the one that the next engine would read.
    @Test(arguments: [false, true]) func onItsWayElsewhere(isAsked: Bool) async throws {
        let (a, b) = try await base.pair()
        _ = try await lose(.newest, from: a, writtenBy: b)
        let before = await a.entry
        let place = try await a.store.syncState().place, id = try await a.id()
        try await a.change { entry in
            entry?.remote = newOptions
            guard isAsked, let new = entry?.place else { return }
            entry?.origin = GraphOrigin(.move, from: place, to: new, device: id)
        }
        await a.stopEngine()
        await #expect {
            _ = try await a.recovery.rebuild()
        } throws: {
            "\($0)".contains(isAsked ? "asked for already" : "its configuration names ")
                && "\($0)".hasSuffix("(log-incomplete)")
        }
        await a.set(before)
        #expect(try await a.recovery.rebuild())
        try await base.world.settle([a, b])
        try await expectEqual(a, b)
    }

    /// The engine goes on with a rebuild that nobody asked it for, so a notice tells the user, also
    /// if the program was killed after any of its transactions.
    @Test(arguments: 1...5) func whileItIsInterrupted(commitsBeforeKill: Int) async throws {
        let (a, b) = try await base.pair()
        _ = try await lose(.newest, from: a, writtenBy: b)
        try await a.store.run("INSERT INTO meta VALUES ('maintenance', 'rebuilding')")
        await a.stopEngine()
        let commits = Shared(0)
        a.world.commit.change {
            $0 = {
                if commits.change({ $0 += 1; return $0 }) >= commitsBeforeKill { throw Stopped() }
            }
        }
        _ = try? await a.cycle()
        await a.stopEngine()
        a.world.commit.change { $0 = {} }
        try await a.cycle()
        #expect(try await a.store.maintenance() == nil)
        #expect(try await a.store.notices() == ["changes lost: \(LogStore.lostChanges)"])
        #expect(try await a.store.dismissNotices() == 1)
        try await base.world.settle([a, b])
        #expect(try await a.store.notices() == [])
        try await expectEqual(a, b)
    }
}

extension LogStore {
    fileprivate func newestID() throws -> ChangeID { try changeID(syncState().newestChange) }
}
