import Foundation
@testable import GraphStore
import SQLite3
import Testing

/// Holds the database's write lock through another connection (as another
/// process's long write transaction would) while `body` runs.
func whileWriteLocked<T>(_ directory: URL, _ body: () async throws -> T) async throws -> T {
    var db: OpaquePointer?
    let path = directory.appending(path: GraphStore.databaseFileName).path
    guard sqlite3_open(path, &db) == SQLITE_OK,
        sqlite3_exec(db, "BEGIN IMMEDIATE", nil, nil, nil) == SQLITE_OK
    else { throw GraphStoreError.notAGraph(directory) }
    defer {
        sqlite3_exec(db, "ROLLBACK", nil, nil, nil)
        sqlite3_close(db)
    }
    return try await body()
}

/// Copies of a database (docs/storage-sync.md): a database whose copy marker
/// differs takes a new identity before it writes.
@Suite struct CopyTests {
    static let machineA = Data(repeating: 0xa, count: 16)
    static let machineB = Data(repeating: 0xb, count: 16)

    func options(_ time: ManualTime, _ machine: Data) -> GraphStore.Options {
        .init(now: { time.now }, machineID: { machine })
    }

    @Test func markerHoldsMachineAndInode() async throws {
        let dir = temporaryGraphDirectory()
        let store = try await GraphStore.create(
            at: dir, options: options(ManualTime(), Self.machineA))
        let marker = try #require(try await store.metaBlob("copy_marker"))
        let inode = try FileManager.default.attributesOfItem(
            atPath: dir.appending(path: GraphStore.databaseFileName).path)[.systemFileNumber]
            as! UInt64
        var expected = Self.machineA
        for shift in stride(from: 56, through: 0, by: -8) {
            expected.append(UInt8(truncatingIfNeeded: inode >> UInt64(shift)))
        }
        #expect(marker == expected)
        #expect(try await store.maintenance() == nil)
        // Reopening on the same machine keeps the identity.
        let again = try await GraphStore.open(at: dir, options: options(ManualTime(), Self.machineA))
        #expect(again.deviceID == store.deviceID)
    }

    @Test func copyRenumbersItsUnuploadedOperations() async throws {
        let time = ManualTime()
        let dir = temporaryGraphDirectory()
        let store = try await GraphStore.create(
            at: dir, mode: .synced, options: options(time, Self.machineA))
        let old = store.deviceID
        try await store.insertEdge(edge("a", "l", "b"))  // seq 1
        try await store.insertEdge(edge("a", "m", "b"))  // seq 2: (old, 2, 0)
        let uploaded = try await ownOperations(store)
        try await store.markUploaded(device: store.deviceID, through: 2, key: nil)
        time.advance(by: 1)
        try await store.insertEdge(edge("b", "l", "c"))  // seq 3: add node c, add edge
        time.advance(by: 1)
        // Seq 4 removes (old, 3, 1), and (old, 2, 0) from an uploaded
        // operation, which keeps its identity.
        try await store.write { tx in
            _ = try tx.removeEdge(edge("b", "l", "c"))
            _ = try tx.removeEdge(edge("a", "m", "b"))
        }
        // Own operations need not be contiguous: seqs 5-9 are not in `op`
        // (as if another copy's had been applied), and tags and tombstones of
        // the old id that no own operation in `op` created stay as they are.
        try await store.sql("UPDATE meta SET value = 10 WHERE key = 'next_seq'")
        try await store.sql("INSERT INTO node VALUES (x'\(old.hex)', 7, 0, '\(nid("foreign"))')")
        try await store.sql("INSERT INTO tombstone VALUES (x'\(old.hex)', 8, 0)")
        time.advance(by: 1)
        try await store.setData(Data("x".utf8), for: nid("c"))  // seq 10
        let before = (try await store.edges(), try await store.nodes(), try await store.allData())

        // The directory is "restored" on another machine.
        let copy = try await GraphStore.open(at: dir, options: options(time, Self.machineB))
        let new = copy.deviceID
        #expect(new != old)
        #expect(try await copy.maintenance() == nil)
        #expect(try await copy.edges() == before.0)
        #expect(try await copy.nodes() == before.1)
        #expect(try await copy.allData() == before.2)
        #expect(try await copy.versionVector() == [old: 2, new: 3])
        #expect(try await copy.lastOwnSeq() == 3)
        #expect(try await copy.uploadedSeq() == 0)
        // Set to 0 where recorded, as the CLI does.
        #expect(try await copy.syncInteger(SyncStateKey.uploadedSeq) == 0)
        #expect(try await copy.count("op", where: "device = x'\(old.hex)'") == 0)
        #expect(try await copy.count("edge", where: "device = x'\(old.hex)' AND seq > 2") == 0)
        #expect(try await copy.count("node", where: "device = x'\(old.hex)' AND seq = 7") == 1)
        #expect(try await copy.count(
            "tombstone", where: "device = x'\(old.hex)' AND seq IN (2, 8)") == 2)
        #expect(try await copy.count("data", where: "device = x'\(new.hex)'") == 1)
        let renumbered = try await ownOperations(copy)
        #expect(renumbered.count == 3)
        guard case .v1(let removal, true) = try GraphOperation.decode(renumbered[1]) else {
            Issue.record("expected a valid operation")
            return
        }
        #expect(removal.id == OperationID(device: new, seq: 2))
        #expect(removal.actions == [
            .removeEdge(edge("b", "l", "c"), removed: [ActionTag(device: new, seq: 1, index: 1)]),
            .removeEdge(edge("a", "m", "b"), removed: [ActionTag(device: old, seq: 2, index: 0)]),
        ])
        try await copy.sql(
            "DELETE FROM node WHERE seq = 7; DELETE FROM tombstone WHERE seq = 8")

        // A fresh device that receives the uploaded operation and the
        // renumbered ones has the same state, data timestamps included.
        let other = try await GraphStore.create(
            at: temporaryGraphDirectory(), mode: .synced, graphID: store.graphID,
            options: options(time, Self.machineA))
        try await other.applyRemote(uploaded + renumbered)
        #expect(try await other.materializedSnapshot() == copy.materializedSnapshot())

        // The new marker is recorded: opening again keeps the new identity.
        let again = try await GraphStore.open(at: dir, options: options(time, Self.machineB))
        #expect(again.deviceID == new)
        // Writes from then on use the new identity, even through a store that
        // was opened before (as another process would have).
        try await store.addNode(nid("later"))
        #expect(try await copy.versionVector()[new] == 4)
    }

    /// The check waits while maintenance is set, and the first write after it
    /// is clear checks; opening meanwhile neither fails nor writes.
    /// Writes an own operation into `op` directly, as a newer writer would.
    func insertOwnOperation(
        _ store: GraphStore, seq: UInt64, _ value: CBOR, fullyDecoded: Bool
    ) async throws {
        try await store.sql(
            """
            INSERT INTO op (device, seq, hlc_wall, hlc_counter, bytes, fully_decoded)
            VALUES (X'\(store.deviceID.hex)', \(seq), \(seq), 0, X'\(value.encoded().hexString)',
              \(fullyDecoded ? 1 : 0));
            INSERT OR REPLACE INTO meta (key, value) VALUES ('next_seq', \(seq + 1));
            INSERT OR REPLACE INTO version_vector (device, seq)
              VALUES (X'\(store.deviceID.hex)', \(seq));
            """)
    }

    /// Renumbering rewrites only the device, the seq and the renumbered
    /// tags: keys this version does not know stay, in the operation and in
    /// its actions, and so does the stored `fully_decoded`.
    @Test func renumberingKeepsUnknownData() async throws {
        let dir = temporaryGraphDirectory()
        let store = try await GraphStore.create(
            at: dir, mode: .synced, options: options(ManualTime(), Self.machineA))
        let old = store.deviceID
        let n = CBOR.text(nid("n"))
        try await insertOwnOperation(store, seq: 1, .map([
            0: .unsigned(1), 1: .bytes(old.bytes), 2: .unsigned(1), 3: .unsigned(1),
            4: .unsigned(0), 5: .array([.map([0: .unsigned(3), 1: n, 7: .text("extra")])]),
            9: .text("newer field"),
        ]), fullyDecoded: false)
        try await insertOwnOperation(store, seq: 2, .map([
            0: .unsigned(1), 1: .bytes(old.bytes), 2: .unsigned(2), 3: .unsigned(2),
            4: .unsigned(0), 5: .array([.map([
                0: .unsigned(4), 1: n,
                4: .array([ActionTag(device: old, seq: 1, index: 0).cbor]),
                8: .unsigned(8),
            ])]),
        ]), fullyDecoded: true)
        let copy = try await GraphStore.open(at: dir, options: options(ManualTime(), Self.machineB))
        let new = copy.deviceID
        #expect(new != old)
        let rows = try await copy.operations(device: new, after: 0)
        #expect(rows.map(\.id.seq) == [1, 2])
        #expect(try CBOR.decode(rows[0].bytes) == .map([
            0: .unsigned(1), 1: .bytes(new.bytes), 2: .unsigned(1), 3: .unsigned(1),
            4: .unsigned(0), 5: .array([.map([0: .unsigned(3), 1: n, 7: .text("extra")])]),
            9: .text("newer field"),
        ]))
        #expect(try CBOR.decode(rows[1].bytes) == .map([
            0: .unsigned(1), 1: .bytes(new.bytes), 2: .unsigned(2), 3: .unsigned(2),
            4: .unsigned(0), 5: .array([.map([
                0: .unsigned(4), 1: n,
                4: .array([ActionTag(device: new, seq: 1, index: 0).cbor]),
                8: .unsigned(8),
            ])]),
        ]))
        #expect(try await copy.count("op", where: "fully_decoded = 0") == 1)
        #expect(try await copy.count("op", where: "seq = 1 AND fully_decoded = 0") == 1)
    }

    /// An own operation in a format this version does not know can't be
    /// renumbered: a copy holding one still opens and reads, and refuses to
    /// write (with a readable message) until a newer version takes the new
    /// identity. The CLI behaves the same.
    @Test func aCopyWithANewerOwnOperationReadsButDoesNotWrite() async throws {
        let dir = temporaryGraphDirectory()
        let store = try await GraphStore.create(
            at: dir, mode: .synced, options: options(ManualTime(), Self.machineA))
        try await store.addNode(nid("kept"))
        try await store.markUploaded(device: store.deviceID, through: 1, key: nil)
        try await insertOwnOperation(store, seq: 2, .map([
            0: .unsigned(2), 1: .bytes(store.deviceID.bytes), 2: .unsigned(2),
        ]), fullyDecoded: false)
        let copy = try await GraphStore.open(at: dir, options: options(ManualTime(), Self.machineB))
        #expect(copy.deviceID == store.deviceID)
        #expect(try await copy.nodeExists(nid("kept")))
        await #expect(throws: GraphStoreError.ownOperationUnreadable(
            seq: 2, reason: "it uses format version 2")
        ) {
            try await copy.addNode(nid("refused"))
        }
        #expect(GraphStoreError.ownOperationUnreadable(seq: 2, reason: "it uses format version 2")
            .description.contains("update"))
    }

    /// A new identity deletes only the old id's operations above
    /// uploaded_seq (renumbering them); a kept, partially decoded own
    /// operation at or below it (from a rebuild by an older version) is
    /// uploaded already and stays, to be applied again after an upgrade.
    @Test func aNewIdentityKeepsPartiallyDecodedUploadedOperations() async throws {
        let dir = temporaryGraphDirectory()
        let store = try await GraphStore.create(
            at: dir, mode: .synced, options: options(ManualTime(), Self.machineA))
        let old = store.deviceID
        try await store.addNode(nid("a"))  // seq 1, uploaded
        try await store.addNode(nid("b"))  // seq 2, not uploaded
        try await store.sql("UPDATE op SET fully_decoded = 0 WHERE seq = 1")
        try await store.markUploaded(device: old, through: 1, key: nil)
        let copy = try await GraphStore.open(at: dir, options: options(ManualTime(), Self.machineB))
        #expect(copy.deviceID != old)
        #expect(try await copy.count("op", where: "fully_decoded = 0") == 1)
        #expect(try await copy.operations(device: old, after: 0).map(\.id.seq) == [1])
        #expect(try await copy.operations(device: copy.deviceID, after: 0).map(\.id.seq) == [1])
    }

    @Test func theCheckWaitsForMaintenance() async throws {
        let time = ManualTime()
        let dir = temporaryGraphDirectory()
        let store = try await GraphStore.create(
            at: dir, mode: .synced, options: options(time, Self.machineA))
        try await store.addNode(nid("a"))
        let old = store.deviceID
        for maintenance in ["migrating", "rebuilding", "something-new"] {
            try await store.sql(
                "UPDATE meta SET value = '\(maintenance)' WHERE key = 'maintenance'")
            let copy = try await whileWriteLocked(dir) {
                try await GraphStore.open(at: dir, options: options(time, Self.machineB))
            }
            #expect(copy.deviceID == old, "\(maintenance)")
            #expect(try await copy.versionVector() == [old: 1], "\(maintenance)")
        }
        try await store.sql("UPDATE meta SET value = NULL WHERE key = 'maintenance'")
        let copy = try await GraphStore.open(at: dir, options: options(time, Self.machineB))
        #expect(copy.deviceID != old)
        // A store opened during the maintenance checks at its first write.
        try await store.sql("UPDATE meta SET value = 'rebuilding' WHERE key = 'maintenance'")
        let early = try await GraphStore.open(at: dir, options: options(time, Self.machineA))
        let renewed = copy.deviceID
        try await store.sql("UPDATE meta SET value = NULL WHERE key = 'maintenance'")
        try await early.addNode(nid("b"))
        #expect(early.deviceID != renewed)
        #expect(try await early.versionVector()[early.deviceID] == 2)
    }

    /// A read-only open never writes, not even a new identity.
    @Test func readOnlyOpeningNeverWrites() async throws {
        let time = ManualTime()
        let dir = temporaryGraphDirectory()
        let store = try await GraphStore.create(
            at: dir, mode: .synced, options: options(time, Self.machineA))
        try await store.addNode(nid("a"))
        let reader = try await whileWriteLocked(dir) {
            try await GraphStore.open(
                at: dir, options: options(time, Self.machineB), readOnly: true)
        }
        #expect(reader.deviceID == store.deviceID)
        #expect(try await reader.nodeExists(nid("a")))
        await #expect(throws: GraphStoreError.self) { try await reader.addNode(nid("b")) }
        let again = try await GraphStore.open(at: dir, options: options(time, Self.machineA))
        #expect(again.deviceID == store.deviceID)
    }

    @Test func localCopyTakesAFreshDeviceID() async throws {
        let dir = temporaryGraphDirectory()
        let store = try await GraphStore.create(at: dir, options: options(ManualTime(), Self.machineA))
        try await store.addNode(nid("a"))
        let copy = try await GraphStore.open(at: dir, options: options(ManualTime(), Self.machineB))
        #expect(copy.deviceID != store.deviceID)
        #expect(try await copy.nodeExists(nid("a")))
    }
}

@Suite struct MaintenanceTests {
    @Test func clientsRefuseToWriteDuringMaintenance() async throws {
        let store = try await makeDevices(1)[0]
        try await store.addNode(nid("a"))
        try await store.beginRebuild()
        #expect(try await store.maintenance() == .rebuilding)
        await #expect(throws: GraphStoreError.inMaintenance(.rebuilding)) {
            try await store.addNode(nid("b"))
        }
        await #expect(throws: GraphStoreError.inMaintenance(.rebuilding)) {
            try await store.want(BlobHash(of: Data()))
        }
        // Another process opening the graph meanwhile can read it.
        let other = try await GraphStore.open(at: store.directory)
        #expect(try await other.maintenance() == .rebuilding)
        // The kept own operation comes back when the rebuild finishes.
        try await store.finishRebuild()
        #expect(try await store.nodeExists(nid("a")))
        try await store.addNode(nid("b"))
        #expect(try await store.versionVector()[store.deviceID] == 2)
    }

    @Test func checkedAtEveryWriteNotOnlyOnOpening() async throws {
        let store = try await makeDevices(1)[0]
        let other = try await GraphStore.open(at: store.directory)
        try await other.sql("UPDATE meta SET value = 'migrating' WHERE key = 'maintenance'")
        await #expect(throws: GraphStoreError.inMaintenance(.migrating)) {
            try await store.addNode(nid("a"))
        }
        // Not even the engine writes during a migration.
        await #expect(throws: GraphStoreError.inMaintenance(.migrating)) {
            try await store.applyRemote([])
        }
        try await other.sql("UPDATE meta SET value = NULL WHERE key = 'maintenance'")
        try await other.sql("PRAGMA user_version = 2")
        await #expect(throws: GraphStoreError.newerSchema(found: 2, supported: 1)) {
            try await store.addNode(nid("a"))
        }
    }

    @Test func ownVersionVectorAdvancesOnlyWhenContiguous() async throws {
        let store = try await makeDevices(1)[0]
        try await store.addNode(nid("a"))
        try await store.sql("DELETE FROM version_vector")  // as during a rebuild
        try await store.addNode(nid("b"))
        #expect(try await store.versionVector().isEmpty)
    }
}

@Suite struct ValidityTests {
    func invalidOperation(device: DeviceID, seq: UInt64) -> Data {
        CBOR.map([
            0: .unsigned(1), 1: .bytes(device.bytes), 2: .unsigned(seq),
            3: .unsigned(GraphOperation.integerLimit), 4: .unsigned(0), 5: .array([]),
        ]).encoded()
    }

    @Test func invalidOperationsApplyAsEmpty() async throws {
        let devices = try await makeDevices(2)
        let (a, b) = (devices[0], devices[1])
        try await a.addNode(nid("first"))
        let first = try await ownOperations(a)[0]
        let third = GraphOperation(
            device: a.deviceID, seq: 3, hlc: HLC(wall: 1_760_000_000_000, counter: 5),
            actions: [.addNode(nid("third"))])
        let report = try await b.applyRemote(
            [third.encoded(), invalidOperation(device: a.deviceID, seq: 2), first])
        #expect(report.invalid == 1)
        #expect(report.applied == 3)
        #expect(try await b.versionVector()[a.deviceID] == 3)
        #expect(try await b.nodeExists(nid("third")))
        #expect(try await b.invalidOperationCount() == 1)
        let notices = try await b.notices()
        #expect(notices.count == 1)
        #expect(notices.first?.hasPrefix("invalid operation: ") == true)
        #expect(notices.first?.hasSuffix("it was applied as an empty operation") == true)
        // Dismissing them is a user's.
        try await b.dismissNotices()
        #expect(try await b.notices().isEmpty)
        // Bytes whose device and seq cannot be read are refused.
        await #expect(throws: GraphStoreError.self) {
            try await b.applyRemote([CBOR.array([]).encoded()])
        }
    }

    @Test func duplicatesAreSkippedNotDeferred() async throws {
        let devices = try await makeDevices(2)
        try await devices[0].addNode(nid("a"))
        let ops = try await ownOperations(devices[0])
        try await devices[1].applyRemote(ops)
        let v2 = CBOR.map([0: .unsigned(2), 1: .bytes(devices[0].deviceID.bytes), 2: .unsigned(1)])
        let report = try await devices[1].applyRemote([v2.encoded()])
        #expect(report.duplicates == 1)
        #expect(try await devices[1].count("deferred") == 0)
    }

    @Test func writersRefuseInvalidText() async throws {
        let store = try await makeDevices(1)[0]
        await #expect(throws: GraphStoreError.invalidNodeID("a")) {
            try await store.insertEdge(GraphEdge(source: "a", label: "l", sink: nid("b")))
        }
        await #expect(throws: GraphStoreError.invalidLabel("a\u{0}b")) {
            try await store.insertEdge(edge("a", "a\u{0}b", "b"))
        }
        await #expect(throws: GraphStoreError.invalidNodeID("Ab3dEf6hIj9é")) {
            try await store.addNode("Ab3dEf6hIj9é")
        }
        #expect(try await store.count("op") == 0)
    }

    @Test func removalKillsTheTagInEitherTable() async throws {
        let devices = try await makeDevices(2)
        let (a, b) = (devices[0], devices[1])
        try await a.insertEdge(edge("s", "l", "o"))
        try await b.applyRemote(ownOperations(a))
        // A remove-node action listing an edge tag (index 2: after the two
        // add-node actions) kills the edge.
        let remover = GraphOperation(
            device: DeviceID.random(), seq: 1, hlc: HLC(wall: 1_760_000_000_000, counter: 9),
            actions: [.removeNode(nid("s"), removed: [ActionTag(device: a.deviceID, seq: 1, index: 2)])])
        try await b.applyRemote([remover.encoded()])
        #expect(try await b.edges().isEmpty)
        #expect(try await b.count("tombstone") == 1)
    }
}

@Suite struct TextAndNodeTests {
    @Test func canonicallyEquivalentLabelsAreDifferent() async throws {
        let store = try await makeDevices(1)[0]
        let nfc = edge("a", "caf\u{e9}", "b")
        let nfd = edge("a", "cafe\u{301}", "b")
        #expect(nfc.label == nfd.label)  // Swift's String == says equal...
        #expect(nfc != nfd)  // ...edges do not.
        try await store.insertEdge(nfc)
        #expect(try await store.write { try $0.ensureEdge(nfd) })  // not the same edge
        #expect(try await store.edges() == [nfc, nfd])
        #expect(try await store.node(nid("a"))?.outgoing.count == 2)
        try await store.removeEdge(nfd)
        #expect(try await store.edges() == [nfc])
        #expect(Array(try await store.edges()).first?.label.unicodeScalars.count == 4)
    }

    @Test func insertingAnEdgeAddsItsEndpoints() async throws {
        let store = try await makeDevices(1)[0]
        try await store.insertEdge(edge("a", "l", "a"))
        guard case .v1(let op, _) = try GraphOperation.decode(try await ownOperations(store)[0])
        else { return }
        #expect(op.actions == [.addNode(nid("a")), .addEdge(edge("a", "l", "a"))])
        try await store.removeEdge(edge("a", "l", "a"))
        #expect(try await store.nodeExists(nid("a")))
        // The origin always exists, so it gets no add-node action.
        try await store.insertEdge(edge(NID.origin, "l", "b"))
        guard case .v1(let second, _) = try GraphOperation.decode(
            try await ownOperations(store).last!) else { return }
        #expect(second.actions == [.addNode(nid("b")), .addEdge(edge(NID.origin, "l", "b"))])
    }

    @Test func dataMakesANodeExistAndSettingItAddsTheNode() async throws {
        let devices = try await makeDevices(2)
        let (a, b) = (devices[0], devices[1])
        try await a.setData(Data("d".utf8), for: nid("n"))
        guard case .v1(let op, _) = try GraphOperation.decode(try await ownOperations(a)[0])
        else { return }
        #expect(op.actions.count == 2)
        #expect(op.actions.first == .addNode(nid("n")))
        // A node that has only data (written by another implementation).
        let only = GraphOperation(
            device: DeviceID.random(), seq: 1, hlc: HLC(wall: 1, counter: 0),
            actions: [.setData(node: nid("m"), blob: BlobRef(hash: BlobHash(of: Data()), size: 0))])
        try await b.applyRemote([only.encoded()])
        #expect(try await b.nodeExists(nid("m")))
        #expect(try await b.nodes().contains(nid("m")))
    }
}

@Suite struct BlobDurabilityTests {
    @Test func damagedBlobFilesAreReplaced() async throws {
        let store = try await GraphStore.create(at: temporaryGraphDirectory())
        let content = Data("content".utf8)
        let ref = try store.blobs.write(content)
        try Data("damaged".utf8).write(to: store.blobs.url(for: ref.hash))
        #expect(!store.blobs.isIntact(ref.hash))
        try store.blobs.write(content)
        #expect(try store.blobs.read(ref.hash, verify: true) == content)
    }

    @Test func wantingAgainClearsTheError() async throws {
        let store = try await makeDevices(1)[0]
        let hash = BlobHash(of: Data("x".utf8))
        try await store.want(hash, pinned: true)
        try await store.recordBlobFailure(hash, error: "failed")
        try await store.recordBlobFailure(hash, error: "failed")
        #expect(try await store.blobWant(hash)?.attempts == 2)
        try await store.want(hash)
        let want = try #require(try await store.blobWant(hash))
        #expect(want.error == nil && want.attempts == 0 && want.pinned)
        try await store.storeDownloadedBlob(Data("x".utf8), hash: hash)
        #expect(try await store.blobWant(hash)?.presentAt != nil)
    }
}
