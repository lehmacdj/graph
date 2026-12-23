import Foundation
import GraphEncryption
import GraphLog
import GraphStore

/// Making the tables again from the log
/// (docs/storage-sync-next/rebuilding-and-recovery.md, Rebuilding).
extension LogStore {
    /// Empties the tables of a local graph and applies its log again, after a
    /// bug has damaged them. If this was interrupted, calling it again
    /// finishes it, and until then the graph can't be written. It refuses
    /// before it changes anything if the log can't give every change back.
    public func rebuildFromLog() async throws {
        guard try mode() == .local else { throw LogStoreError.rebuildNeedsLocalGraph }
        if try !isUnfinishedReplay() {
            // Reading a long log takes a while, so it doesn't hold up writers.
            let checked = try db.readTransaction { try checkLog(above: [:]) }
            try await transaction(isRebuilding: true) {
                if try isUnfinishedReplay() { return }
                _ = try checkLog(above: checked)
                try goBack()
            }
        }
        while try await transaction(isRebuilding: true, { try replayBatch() }) {}
        announceChange()
    }

    /// Whether the graph is being rebuilt from its log, and only has to apply
    /// changes.
    func isUnfinishedReplay() throws -> Bool {
        try tables.maintenance() == .rebuilding
            && tables.mode() == .local
            && tables.syncState(SyncStateKey.rebuildSource)?.text == "log"
            && tables.syncState(SyncStateKey.rebuildReady)?.int64 == 1
    }

    /// Checks that the log has every operation that made the tables, and that
    /// this program can apply them. Those up to `checked` were checked before.
    /// - Returns: the last seq of each device that is checked now.
    private func checkLog(above checked: [DeviceID: UInt64]) throws -> [DeviceID: UInt64] {
        let applied = try versionVector()
        var largest = 0
        for (device, last) in applied {
            var seq = checked[device] ?? 0
            while seq < last {
                seq += 1
                let id = OperationID(device: device, seq: seq)
                guard let bytes = try tables.operation(id, in: .op) else {
                    throw LogStoreError.incompleteLog(device: device, seq: seq)
                }
                _ = try readableVerdict(of: bytes, id)
                largest = max(largest, bytes.count)
            }
        }
        try checkSpace(forChangeOf: Int64(largest))
        return applied
    }

    /// The verdict on an operation of the log, if this program can apply it.
    private func readableVerdict(of bytes: ByteSource, _ id: OperationID) throws -> OperationVerdict {
        let verdict = try LogOperation.read(bytes)
        guard verdict.id == id else {
            throw LogStoreError.damagedOperation(device: id.device, seq: id.seq)
        }
        if case .waits = verdict {
            throw LogStoreError.rebuildNeedsUpgrade(device: id.device, seq: id.seq)
        }
        return verdict
    }

    /// A large change can grow the WAL to about twelve times its size.
    private func checkSpace(forChangeOf size: Int64) throws {
        guard size > options.itemCap else { return }
        let values = try directory.resourceValues(forKeys: [.volumeAvailableCapacityKey])
        guard let available = values.volumeAvailableCapacity.map(Int64.init) else { return }
        guard available >= 12 * size else {
            throw LogStoreError.tooLittleSpace(
                change: size, needed: 12 * size, available: available)
        }
    }

    private func goBack() throws {
        try tables.setMeta("maintenance", Maintenance.rebuilding.rawValue)
        try tables.setSyncState(SyncStateKey.rebuildSource, "log")
        try tables.raiseTagGeneration()
        for table in ["edge", "node", "node_time", "tombstone", "data", "version_vector"] {
            try db.run("DELETE FROM \(table)")
        }
        try tables.setSyncState(SyncStateKey.invalidOperations, 0)
        try tables.setSyncState(SyncStateKey.rebuildReady, 1)
    }

    /// Applies about a second's worth of changes, or one large change. When
    /// nothing can apply any more, it ends the rebuild.
    /// - Returns: whether there may be more.
    private func replayBatch() throws -> Bool {
        // Another program may have finished it.
        guard try isUnfinishedReplay() else { return false }
        let own = OperationID(device: try deviceID(), seq: try tables.nextSeq())
        let devices = try db.rows("SELECT device FROM op UNION SELECT device FROM deferred")
            .map { DeviceID(uncheckedBytes: $0.blob(0)) }
        var size = 0
        for device in devices {
            while true {
                let id = OperationID(device: device, seq: try tables.appliedSeq(device) + 1)
                let kept = try tables.operation(id, in: .op)
                guard let bytes = try kept ?? tables.operation(id, in: .deferred) else { break }
                // A large change gets a transaction of its own.
                if size > 0, size + bytes.count > Self.batchSize { return true }
                let applied = kept == nil
                    ? try receive(bytes, try LogOperation.read(bytes)) : try replay(bytes, id)
                if !applied { break }
                size += bytes.count
            }
        }
        let last = try tables.appliedSeq(own.device)
        guard last + 1 == own.seq else {
            throw LogStoreError.incompleteLog(device: own.device, seq: last + 1)
        }
        try tables.setMeta("maintenance", SQLValue.null)
        try db.run(
            "DELETE FROM sync_state WHERE key IN (?, ?)",
            [SyncStateKey.rebuildSource, SyncStateKey.rebuildReady])
        return false
    }

    /// Applies an operation that is in the log. Another device's stays there
    /// and waits if this program can't read it, or if its time is too far
    /// ahead.
    private func replay(_ bytes: ByteSource, _ id: OperationID) throws -> Bool {
        let own = try deviceID()
        let verdict: OperationVerdict
        do {
            verdict = try readableVerdict(of: bytes, id)
        } catch LogStoreError.rebuildNeedsUpgrade where id.device != own {
            return false
        }
        if bytes.count > options.itemCap { try announceLongWrite() }
        switch verdict {
        case .valid(let header): if try !apply(bytes, header) { return false }
        case .invalid: try tables.countInvalidOperation()
        case .waits, .noIdentity: break  // `readableVerdict` has thrown
        }
        try tables.setAppliedSeq(id.device, id.seq)
        return true
    }
}
