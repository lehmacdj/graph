import Foundation
@testable import GraphStore
@testable import GraphSync
import Testing

/// GraphKit opens databases that ge wrote (docs/storage-sync-vectors/
/// fixtures/ge, made by generate-ge.sh) and finds what docs/storage-sync.md
/// says it must: the schema, the version vector, the operations (which its
/// engine uploads as they are, and which it encodes to the same bytes), the
/// data and the wants; and taking a new identity in a copy does what ge does.
@Suite struct GeFixtureTests {
    /// The labels that the scenarios give the edges from the origin: café
    /// written precomposed (NFC) and with a combining accent (NFD), which
    /// are two different labels.
    static let cafeNFC = "caf\u{E9}"
    static let cafeNFD = "cafe\u{301}"

    /// Checks the operations of the device kept in `op`: each decodes as a
    /// fully decoded version 1 operation of its row's device and seq and
    /// timestamp, and GraphKit's encoding of it is ge's, byte for byte.
    func expectOwnOperations(_ dir: URL, device: DeviceID, seqs: [UInt64]) throws {
        let rows = try queryRows(
            dir,
            """
            SELECT seq, hlc_wall, hlc_counter, hex(bytes), fully_decoded FROM op
            WHERE device = x'\(device.hex)' ORDER BY seq
            """)
        #expect(rows.map { UInt64($0[0]) } == seqs)
        for row in rows {
            let bytes = try #require(Data(hex: row[3].lowercased()))
            guard case .v1(let op, let fullyDecoded) = try GraphOperation.decode(bytes) else {
                Issue.record("seq \(row[0]) is not of version 1")
                continue
            }
            #expect(fullyDecoded && row[4] == "1")
            #expect(op.device == device && op.seq == UInt64(row[0]))
            #expect(op.hlc == HLC(wall: UInt64(row[1])!, counter: UInt32(row[2])!))
            #expect(op.encoded() == bytes, "seq \(row[0])")
        }
    }

    /// Uploads everything pending of the store with an engine on an empty
    /// in-memory remote, and checks that the segments hold exactly the
    /// operations of `op` (their bytes as ge wrote them), and that every
    /// blob they refer to was uploaded before them.
    func expectUploadsAsWritten(_ store: GraphStore) async throws {
        let device = store.deviceID
        let written = try await store.operations(device: device, after: store.uploadedSeq())
        let remote = InMemoryObjectStore()
        let engine = try await engine(store, remote)
        try await engine.flush()
        #expect(try await store.uploadedSeq() == written.last?.id.seq)
        let uploaded = try await segments(remote).filter { $0.device == device }
        #expect(uploaded.flatMap(\.operations) == written.map(\.bytes))
        #expect(uploaded.allSatisfy { $0.graph == store.graphID })
        let log = await remote.writeLog
        for ref in try await store.referencedBlobs() {
            let key = engine.layout.blobKey(ref.hash)
            #expect(await remote.object(key) == (try store.blobs.read(ref.hash, verify: true)))
            let segment = log.firstIndex { $0.hasSuffix(".seg") }
            #expect(try #require(log.firstIndex(of: key)) < #require(segment))
        }
        await engine.simulateExit()
    }

    // MARK: ge/local

    @Test func aLocalGraph() async throws {
        let dir = try Fixtures.original("ge/local")
        try expectSchemaV1(dir)
        let device = try recordedDevice(dir)
        let store = try await GraphStore.open(at: dir)
        #expect(store.deviceID == device)
        #expect(try await store.mode() == .local)
        #expect(try await store.maintenance() == nil)
        #expect(try await store.versionVector().isEmpty)
        #expect(try queryRows(dir, "SELECT count(*) FROM op") == [["0"]])
        // Tags are the device's, from next_seq, as in synced mode.
        let nextSeq = try queryRows(dir, "SELECT value FROM meta WHERE key = 'next_seq'")
        let maxSeq = try queryRows(dir, "SELECT max(seq) FROM edge")
        #expect(UInt64(maxSeq[0][0])! < UInt64(nextSeq[0][0])!)
        #expect(try queryRows(dir, "SELECT DISTINCT hex(device) FROM edge")
            == [[device.hex.uppercased()]])

        let a = try await target(store, "a")
        #expect(try await store.outgoingEdges(of: a).map(\.label) == ["b"])
        #expect(try await content(store, target(store, "note")) == "hello from ge")
        #expect(try await target(store, Self.cafeNFC) != target(store, Self.cafeNFD))
        #expect(try await !store.outgoingEdges(of: NID.origin).contains { $0.label == "gone" })
        // `rm gone` killed the edge's tag, which is in no live table.
        #expect(try queryRows(dir, "SELECT count(*) FROM tombstone") == [["1"]])
        #expect(try queryRows(
            dir,
            """
            SELECT count(*) FROM tombstone t WHERE EXISTS (
              SELECT 1 FROM edge e WHERE (e.device, e.seq, e.idx) = (t.device, t.seq, t.idx))
            OR EXISTS (
              SELECT 1 FROM node n WHERE (n.device, n.seq, n.idx) = (t.device, t.seq, t.idx))
            """) == [["0"]])
    }

    @Test func aCopyOfALocalGraphTakesANewDeviceIdAndKeepsItsTags() async throws {
        let dir = try Fixtures.copy("ge/local")
        let old = try recordedDevice(dir)
        let before = try dump(dir, exceptMeta: ["device_id", "copy_marker"])
        let store = try await GraphStore.open(at: dir)
        #expect(store.deviceID != old)
        #expect(try dump(dir, exceptMeta: ["device_id", "copy_marker"]) == before)
    }

    @Test func switchingALocalGraphToSyncedKeepsItsFacts() async throws {
        let dir = try Fixtures.original("ge/local")
        let store = try await GraphStore.open(at: dir)
        let (edges, nodes, data) = try await (store.edges(), store.nodes(), store.allData())
        try await store.enableSync()
        #expect(try await store.edges() == edges)
        #expect(try await store.nodes() == nodes)
        #expect(try await store.allData() == data)
        try await expectUploadsAsWritten(store)
    }

    // MARK: ge/synced

    @Test func aSyncedGraphWithOperationsToUpload() async throws {
        let dir = try Fixtures.original("ge/synced")
        try expectSchemaV1(dir)
        let store = try await GraphStore.open(at: dir)
        let device = store.deviceID
        #expect(try await store.mode() == .synced)
        #expect(try await store.uploadedSeq() == 0)
        #expect(try queryRows(dir, "SELECT count(*) FROM sync_state") == [["0"]])
        let last = try await store.lastOwnSeq()
        #expect(try await store.versionVector() == [device: last])
        try expectOwnOperations(dir, device: device, seqs: Array(1...last))
        // The clock is the last operation's.
        let lastOp = try #require(try await store.operations(device: device, after: last - 1).first)
        guard case .v1(let op, _) = try GraphOperation.decode(lastOp.bytes) else {
            throw FixtureMissing(path: "a version 1 operation")
        }
        #expect(try await store.clock() == op.hlc)

        let note = try await target(store, "note")
        #expect(try await content(store, note) == "changed by ge")
        let a = try await target(store, "a")
        #expect(try await store.outgoingEdges(of: a).isEmpty)
        #expect(try await target(store, Self.cafeNFC) != target(store, Self.cafeNFD))
        // `rmnf gone` set its data to null: a data row without a hash.
        #expect(try queryRows(dir, "SELECT count(*) FROM data WHERE hash IS NULL") == [["1"]])
        #expect(try await !store.outgoingEdges(of: NID.origin).contains { $0.label == "gone" })
    }

    @Test func theEngineUploadsGesOperationsAsTheyAre() async throws {
        let store = try await GraphStore.open(at: Fixtures.original("ge/synced"))
        try await expectUploadsAsWritten(store)
    }

    /// Another device that applies ge's operations has the rows ge has:
    /// the same tags, tombstones and data winners.
    @Test func anotherDeviceAppliesGesOperationsToGesState() async throws {
        let dir = try Fixtures.original("ge/synced")
        let store = try await GraphStore.open(at: dir)
        let other = try await GraphStore.create(
            at: temporaryGraphDirectory("other"), mode: .synced, graphID: store.graphID)
        let operations = try await store.operations(device: store.deviceID, after: 0)
        let report = try await other.applyRemote(operations.map(\.bytes))
        #expect(report.applied == operations.count && report.deferred == 0)
        #expect(try await other.versionVector() == store.versionVector())
        #expect(try await other.materializedSnapshot() == store.materializedSnapshot())
    }

    // MARK: ge/uploaded and ge/new-identity

    /// A copy of ge/uploaded taking a new identity in GraphKit gives the
    /// database that ge gave the same copy (ge/new-identity), but for the
    /// new device id and the copy marker.
    @Test func takingANewIdentityMatchesGe() async throws {
        let original = try recordedDevice(Fixtures.root.appending(path: "ge/uploaded"))
        let byGe = Fixtures.root.appending(path: "ge/new-identity")
        let geDevice = try recordedDevice(byGe)
        #expect(geDevice != original)

        let dir = try Fixtures.copy("ge/uploaded")
        let store = try await GraphStore.open(at: dir)
        #expect(store.deviceID != original)
        let expected = try dump(byGe, exceptMeta: ["copy_marker"], naming: [geDevice: "NEW"])
        let actual = try dump(
            dir, exceptMeta: ["copy_marker"], naming: [store.deviceID: "NEW"])
        #expect(actual == expected)
        // For a readable failure: what differs.
        #expect(Set(actual).subtracting(expected) == [])
        #expect(Set(expected).subtracting(actual) == [])
    }

    @Test func theOriginalOfACopyKeepsItsIdentity() async throws {
        let dir = try Fixtures.original("ge/uploaded")
        let device = try recordedDevice(dir)
        let store = try await GraphStore.open(at: dir)
        try await store.addNode(NID.random())
        #expect(store.deviceID == device)
        #expect(try await store.uploadedSeq() > 0)
    }

    @Test func aGraphAfterGeTookANewIdentity() async throws {
        let dir = try Fixtures.original("ge/new-identity")
        try expectSchemaV1(dir)
        let old = try recordedDevice(Fixtures.root.appending(path: "ge/uploaded"))
        let oldUploaded = try queryRows(
            Fixtures.root.appending(path: "ge/uploaded"),
            "SELECT value FROM sync_state WHERE key = 'uploaded_seq'")
        let uploaded = try #require(UInt64(oldUploaded.first?.first ?? ""))
        let store = try await GraphStore.open(at: dir)
        let new = store.deviceID
        #expect(new != old)
        #expect(try await store.uploadedSeq() == 0)
        #expect(try await store.cutSeq() == 0)
        let renumbered = try await store.lastOwnSeq()
        #expect(try await store.versionVector() == [old: uploaded, new: renumbered])
        try expectOwnOperations(dir, device: new, seqs: Array(1...renumbered))
        // The kept row of the old id (decoded only in part) is the old id's.
        #expect(try queryRows(dir, "SELECT seq, fully_decoded FROM op WHERE device = x'\(old.hex)'")
            == [[String(uploaded), "0"]])
        // Tags the renumbered operations created are the new id's; the
        // uploaded ones stay the old id's.
        let removedByNew = try queryRows(
            dir, "SELECT DISTINCT hex(device) FROM tombstone ORDER BY 1")
        #expect(Set(removedByNew.map { $0[0] })
            == [old.hex.uppercased(), new.hex.uppercased()])
        #expect(try await content(store, target(store, "note")) == "changed by ge")
        #expect(try queryRows(dir, "SELECT hex(device) FROM data")
            .contains([new.hex.uppercased()]))
    }

    /// The engine uploads the renumbered operations as ge encoded them, and
    /// re-applies the kept row (which then decodes fully, so it goes).
    @Test func theEngineUploadsTheRenumberedOperations() async throws {
        let dir = try Fixtures.original("ge/new-identity")
        let store = try await GraphStore.open(at: dir)
        try await expectUploadsAsWritten(store)
        #expect(try queryRows(dir, "SELECT count(*) FROM op") == [["0"]])
    }

    // MARK: ge/wants

    static let evicted = ["pinned": "pinned by the app", "ruled": "pinned by the rule",
                          "asked": "asked for by ge"]

    @Test func readingWants() async throws {
        let dir = try Fixtures.original("ge/wants")
        try expectSchemaV1(dir)
        let store = try await GraphStore.open(at: dir)
        func want(_ label: String) async throws -> BlobWant {
            let ref = try #require(try await store.data(of: target(store, label)))
            return try #require(try await store.blobWant(ref.hash), "\(label)")
        }
        #expect(try queryRows(dir, "SELECT value FROM meta WHERE key = 'pin_all'") == [["1"]])
        let kept = try await want("kept")
        #expect(kept.pinned && !kept.wanted && kept.error == nil)
        let pinned = try await want("pinned")
        #expect(pinned.pinned && pinned.wanted && pinned.error == nil && pinned.attempts == 0)
        let ruled = try await want("ruled")
        #expect(ruled.pinned && ruled.wanted && ruled.attempts == 1)
        #expect(ruled.error == "the object storage has no such blob (http 404)")
        let asked = try await want("asked")
        #expect(!asked.pinned && asked.wanted && asked.error == nil)

        #expect(try await content(store, target(store, "kept")) == "kept downloaded")
        for label in Self.evicted.keys {
            guard case .remote = try await store.dataState(of: target(store, label)) else {
                Issue.record("\(label)'s blob is on the device")
                continue
            }
        }
    }

    /// The engine downloads what ge wanted and the app pinned, keeps the
    /// pins (without the bit of ge's want) and drops ge's own want.
    @Test func theEngineServesGesWants() async throws {
        let dir = try Fixtures.original("ge/wants")
        let store = try await GraphStore.open(at: dir)
        let remote = InMemoryObjectStore()
        let engine = try await engine(store, remote)
        // The blobs are in the remote, as uploaded by the device before
        // they were evicted.
        for content in Self.evicted.values {
            try await remote.put(engine.layout.blobKey(BlobHash(of: Data(content.utf8))),
                                 data: Data(content.utf8))
        }
        try await engine.flush()
        await engine.blobTransfersFinished()
        await engine.runDueWorkAndBlobTransfers()
        for (label, text) in Self.evicted {
            #expect(try await content(store, target(store, label)) == text)
        }
        func reasons(_ label: String) async throws -> [[String]] {
            let ref = try #require(try await store.data(of: target(store, label)))
            return try queryRows(
                dir,
                """
                SELECT pinned, present_at IS NOT NULL, coalesce(error, '') FROM blob_want
                WHERE hash = x'\(ref.hash.hex)'
                """)
        }
        #expect(try await reasons("pinned") == [["3", "1", ""]])
        #expect(try await reasons("ruled") == [["2", "1", ""]])
        #expect(try await reasons("asked") == [])
        #expect(try await reasons("kept") == [["2", "1", ""]])
        await engine.simulateExit()
    }
}
