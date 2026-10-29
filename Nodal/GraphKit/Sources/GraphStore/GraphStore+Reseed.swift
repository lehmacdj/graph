import Foundation

/// What joining a re-seeded remote could not merge.
public struct JoinReport: Sendable, Equatable {
    /// Nodes whose data differs between this device's state before joining
    /// and the new remote's: reported, not merged, since last-writer-wins
    /// order did not survive the re-seed.
    public var differingData: [String] = []
}

/// docs/storage-sync.md, Re-seeding a lost remote.
extension GraphStore {
    /// Re-seeds a new remote after the old one was lost: under a new graph
    /// id and a fresh device id, seed operations (seq 1 onwards) re-add
    /// every live fact under new tags, to be uploaded to the new prefix (with
    /// the blobs this device has). History before the re-seed is lost. Stop
    /// the engine first; returns the new graph id, under which the graph
    /// must be reopened. Show the id to the user (who gives it to the other
    /// devices to join) only once the engine has uploaded every seed
    /// operation (a `flush` that leaves nothing pending): a joiner that has
    /// the id then finds the whole re-seed.
    public static func reseed(
        at directory: URL, options: Options = Options()
    ) async throws -> GraphID {
        let store = try await open(at: directory, options: options)
        return try await store.reseedClosingRemote()
    }

    private func reseedClosingRemote() throws -> GraphID {
        let newGraphID = GraphID.random()
        let marker = try currentCopyMarker()
        try transaction(.client) {
            guard try tables.mode() == .synced else { throw GraphStoreError.notSynced }
            try forgetRemote(newGraphID: newGraphID)
            try tables.setMeta("device_id", DeviceID.random())
            try tables.setMeta("copy_marker", marker)
            _ = try seedFromCurrentState()
            try refreshIdentity()
        }
        DarwinNotification.post()
        emit(.external)
        return newGraphID
    }

    /// Forgets everything that belongs to the old remote: operations,
    /// deferred operations, the version vector and the engine's state, and
    /// sets the new graph id.
    private func forgetRemote(newGraphID: GraphID) throws {
        try db.execute(
            """
            DELETE FROM op; DELETE FROM deferred; DELETE FROM version_vector;
            DELETE FROM sync_state;
            """)
        try tables.setMeta("graph_id", newGraphID)
    }

    /// Joins a re-seeded remote (the first step; the engine does the rest):
    /// in one transaction with `maintenance = 'new-identity'`, takes a fresh
    /// device id and the new graph id, keeps the current state and the
    /// operations not uploaded to the old remote aside, and empties the
    /// live tables, version vector and tombstones. Once the engine has
    /// downloaded the new remote it merges the kept state back and clears
    /// the maintenance (`finishJoining`), then uploads referenced blobs
    /// that the remote lacks. A local graph is merged the same way (it has
    /// no operations to keep) and becomes synced. Stop the engine first;
    /// reopen the graph afterwards.
    public static func joinReseeded(
        at directory: URL, graphID: GraphID, options: Options = Options()
    ) async throws {
        let store = try await open(at: directory, options: options)
        try await store.beginJoining(graphID)
    }

    private func beginJoining(_ newGraphID: GraphID) throws {
        let marker = try currentCopyMarker()
        try transaction(.client) {
            // A local graph is merged the same way, and becomes synced.
            let wasLocal = try tables.mode() == .local
            let pending = try db.rows(
                "SELECT bytes FROM op WHERE device = ? AND seq > ? ORDER BY seq",
                [deviceID, try tables.uploadedSeq()]
            ).map { CBOR.bytes($0.blob(0)) }
            let edges = try db.rows("SELECT DISTINCT s, l, o FROM edge ORDER BY s, l, o")
                .map { row in CBOR.array([.text(row.text(0)), .text(row.text(1)), .text(row.text(2))]) }
            let nodes = try db.rows("SELECT DISTINCT n FROM node ORDER BY n")
                .map { CBOR.text($0.text(0)) }
            let data = try db.rows(
                "SELECT n, hash, size FROM data WHERE hash IS NOT NULL ORDER BY n"
            ).map { row in CBOR.array([.text(row.text(0)), .bytes(row.blob(1)), .unsigned(row.uint(2))]) }
            let saved = CBOR.array([.array(edges), .array(nodes), .array(data), .array(pending)])
            try forgetRemote(newGraphID: newGraphID)
            try tables.clearMaterialized()
            try tables.setMeta("device_id", DeviceID.random())
            try tables.setMeta("copy_marker", marker)
            try tables.setMeta("next_seq", UInt64(1))
            try tables.setMaintenance(.newIdentity)
            if wasLocal {
                try db.execute(Schema.blobWant)
                try tables.setMeta("mode", Mode.synced.rawValue)
            }
            try tables.setSyncValue(SyncStateKey.joinSavedState, .blob(saved.encoded()))
            try refreshIdentity()
        }
        DarwinNotification.post()
        emit(.external)
    }

    /// Whether the state from before joining a re-seeded remote waits to be
    /// merged back.
    public func isJoining() throws -> Bool {
        try tables.syncValue(SyncStateKey.joinSavedState) != nil
    }

    /// Merges the state kept by `joinReseeded` into the downloaded state, in
    /// seed operations under the new device id: re-adds every edge and node
    /// that the new state lacks, sets data for nodes that had data and have
    /// none now, and then re-issues the operations that were not uploaded to
    /// the old remote by intent (an add re-adds its fact with a fresh tag, as
    /// an explicit add does, a removal removes the tags of that fact live now,
    /// a set-data sets the same value).
    /// Call after the new remote has been downloaded. The same transaction
    /// clears the maintenance (clients write again) and records
    /// `join_uploading_blobs`, under which the engine uploads the blobs the
    /// remote lacks (`endJoinBlobUploads`).
    @discardableResult
    public func finishJoining() throws -> JoinReport {
        var report = JoinReport()
        try write(.engine, seed: true) { tx in
            try tables.setSyncValue(SyncStateKey.joinUploadingBlobs, .integer(1))
            try tables.setMaintenance(nil)
            guard let saved = try tables.syncValue(SyncStateKey.joinSavedState)?.blob,
                let parts = try CBOR.decode(saved).arrayValue, parts.count == 4
            else { return }
            func texts(_ value: CBOR) -> [String] { value.arrayValue?.compactMap(\.textValue) ?? [] }
            // Facts this version would not write (from a database written
            // before node ids were checked) are left out.
            func merge(_ edit: () throws -> Void) throws {
                do {
                    try edit()
                } catch GraphStoreError.invalidNodeID(_), GraphStoreError.invalidLabel(_) {}
            }
            var oldData: [(String, BlobRef)] = []
            for item in parts[2].arrayValue ?? [] {
                guard let fields = item.arrayValue, fields.count == 3,
                    let n = fields[0].textValue,
                    let hash = fields[1].bytesValue.flatMap(BlobHash.init(bytes:)),
                    let size = fields[2].unsignedValue
                else { continue }
                oldData.append((n, BlobRef(hash: hash, size: size)))
            }
            for item in parts[0].arrayValue ?? [] {
                let fields = texts(item)
                guard fields.count == 3 else { continue }
                try merge { try tx.ensureEdge(GraphEdge(source: fields[0], label: fields[1], sink: fields[2])) }
            }
            for n in texts(parts[1]) {
                try merge { try tx.ensureNode(n) }
            }
            for (n, ref) in oldData where try tx.data(of: n) == nil {
                try merge { try tx.setData(ref, for: n) }
            }
            for bytes in parts[3].arrayValue?.compactMap(\.bytesValue) ?? [] {
                guard case .v1(let op, _) = try decode(bytes) else { continue }
                for action in op.actions {
                    try merge {
                        switch action {
                        case .addEdge(let e): try tx.insertEdge(e)
                        case .removeEdge(let e, _): try tx.removeEdge(e)
                        case .addNode(let n): try tx.addNode(n)
                        case .removeNode(let n, _): try tx.removeNodeTags(n)
                        case .setData(let n, let blob): try tx.setData(blob, for: n)
                        case .unknown: break
                        }
                    }
                }
            }
            for (n, ref) in oldData {
                if let current = try tx.data(of: n), current != ref {
                    report.differingData.append(n)
                }
            }
            try pinByRule(tx.allActions)
            try tables.setSyncValue(SyncStateKey.joinSavedState, nil)
        }
        DarwinNotification.post()
        emit(.external)
        return report
    }

    /// Whether the engine has yet to upload the blobs that a joined remote
    /// lacks.
    public func joinUploadsBlobs() throws -> Bool {
        try tables.syncValue(SyncStateKey.joinUploadingBlobs) != nil
    }

    /// Records that the engine uploaded the blobs that a joined remote
    /// lacked.
    public func endJoinBlobUploads() throws {
        try setSyncValue(SyncStateKey.joinUploadingBlobs, nil)
    }
}
