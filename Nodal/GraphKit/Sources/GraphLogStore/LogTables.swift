import Foundation
import GraphEncryption
import GraphLog
import GraphStore

extension ContentHash: SQLBindable {
    package var sqlValue: SQLValue { .blob(bytes) }
}
extension NodeID: SQLBindable {
    package var sqlValue: SQLValue { .text(text) }
}

/// Where whole operations are stored: the log, and those that wait.
enum OperationTable: String {
    case op, deferred
    var chunks: String { rawValue + "_chunk" }
}

/// SQL on the tables, inside a transaction of the caller. Local changes and
/// received ones are applied by the same code, so the tables mean the same
/// however they were written.
struct LogTables {
    let db: SQLiteConnection
    /// The most bytes in one BLOB value.
    let itemCap: Int

    // MARK: Settings

    func meta(_ key: String) throws -> SQLValue {
        guard let row = try db.row("SELECT value FROM meta WHERE key = ?", [key]) else {
            throw GraphStoreError.missingMetadata(key: key)
        }
        return row[0]
    }

    func setMeta(_ key: String, _ value: any SQLBindable) throws {
        try db.run("INSERT OR REPLACE INTO meta (key, value) VALUES (?, ?)", [key, value.sqlValue])
    }

    private func meta<T>(_ key: String, _ read: (SQLValue) -> T?) throws -> T {
        guard let value = read(try meta(key)) else {
            throw GraphStoreError.missingMetadata(key: key)
        }
        return value
    }

    func graphID() throws -> GraphID { try meta("graph_id") { $0.blob.flatMap(GraphID.init) } }
    func deviceID() throws -> DeviceID { try meta("device_id") { $0.blob.flatMap(DeviceID.init) } }
    func mode() throws -> LogStore.Mode {
        try meta("mode") { $0.text.flatMap(LogStore.Mode.init) }
    }
    func nextSeq() throws -> UInt64 { try meta("next_seq") { $0.uint64 } }
    func keepsFullLog() throws -> Bool { try meta("full_log") { $0.int64 } != 0 }

    /// Rises whenever tags may have come to name other writes.
    func tagGeneration() throws -> UInt64 {
        try db.row("SELECT value FROM meta WHERE key = 'tag_generation'")?[0].uint64 ?? 0
    }

    func raiseTagGeneration() throws {
        try setMeta("tag_generation", try tagGeneration() + 1)
    }

    /// The versions of the node's data as this transaction sees them, for a
    /// later one to replace.
    func seenVersions(_ node: NodeID) throws -> SeenVersions {
        SeenVersions(tags: try dataVersions(node).map(\.tag), generation: try tagGeneration())
    }

    func clock() throws -> HLC {
        HLC(
            wall: try meta("hlc_wall") { $0.int64 },
            counter: try meta("hlc_counter") { $0.uint64.flatMap(UInt32.init(exactly:)) })
    }

    func setClock(_ clock: HLC) throws {
        try setMeta("hlc_wall", clock.wall)
        try setMeta("hlc_counter", UInt64(clock.counter))
    }

    func maintenance() throws -> Maintenance? {
        guard let text = try meta("maintenance").text else { return nil }
        guard let maintenance = Maintenance(rawValue: text) else {
            throw GraphStoreError.unknownMaintenance(text)
        }
        return maintenance
    }

    func syncState(_ key: String) throws -> SQLValue? {
        try db.row("SELECT value FROM sync_state WHERE key = ?", [key])?[0]
    }

    func setSyncState(_ key: String, _ value: any SQLBindable) throws {
        try db.run(
            "INSERT OR REPLACE INTO sync_state (key, value) VALUES (?, ?)", [key, value.sqlValue])
    }

    /// Seqs by device, as `waiting_ids` and `former_ids` hold them.
    func deviceSeqs(_ key: String) throws -> [DeviceID: UInt64] {
        guard let value = try syncState(key), value != .null else { return [:] }
        guard let text = value.text,
            let seqs = try? JSONDecoder().decode([String: UInt64].self, from: Data(text.utf8))
        else { throw LogStoreError.damagedSyncState(key: key) }
        var result: [DeviceID: UInt64] = [:]
        for (hex, seq) in seqs {
            guard let device = DeviceID(hex: hex) else {
                throw LogStoreError.damagedSyncState(key: key)
            }
            result[device] = seq
        }
        return result
    }

    func setDeviceSeqs(_ key: String, _ seqs: [DeviceID: UInt64]) throws {
        let encoder = JSONEncoder()
        encoder.outputFormatting = .sortedKeys
        let json = try encoder.encode(
            Dictionary(uniqueKeysWithValues: seqs.map { ($0.key.hex, $0.value) }))
        try setSyncState(key, String(decoding: json, as: UTF8.self))
    }

    func uploadedSeq() throws -> UInt64 { try syncState(SyncStateKey.uploadedSeq)?.uint64 ?? 0 }

    func countInvalidOperation() throws {
        try setSyncState(
            SyncStateKey.invalidOperations,
            (try syncState(SyncStateKey.invalidOperations)?.int64 ?? 0) + 1)
    }

    /// Adds a one-off diagnostic, once, and keeps the latest 50.
    func addNotice(_ kind: NoticeKind, _ text: String) throws {
        let notice = "\(kind.rawValue): "
            + text.split(whereSeparator: \.isNewline).joined(separator: " ")
        var notices = try self.notices()
        guard !notices.contains(where: { $0.utf8.elementsEqual(notice.utf8) }) else { return }
        notices.append(notice)
        try setSyncState(SyncStateKey.notices, notices.suffix(50).joined(separator: "\n"))
    }

    func notices() throws -> [String] {
        (try syncState(SyncStateKey.notices)?.text ?? "").split(separator: "\n").map(String.init)
    }

    // MARK: Devices

    /// The last seq of the device that was applied, 0 if none was.
    func appliedSeq(_ device: DeviceID) throws -> UInt64 {
        try db.row("SELECT seq FROM version_vector WHERE device = ?", [device])?.uint(0) ?? 0
    }

    func setAppliedSeq(_ device: DeviceID, _ seq: UInt64) throws {
        guard seq > 0 else {
            try db.run("DELETE FROM version_vector WHERE device = ?", [device])
            return
        }
        try db.run(
            "INSERT OR REPLACE INTO version_vector (device, seq) VALUES (?, ?)", [device, seq])
    }

    /// The seq that the device announced last, as far as this one has read.
    func head(_ device: DeviceID) throws -> UInt64 {
        try db.row("SELECT head FROM device WHERE device = ?", [device])?.uint(0) ?? 0
    }

    /// Whether the head of the operation's device lets it apply. No head
    /// limits the operations of a local graph.
    func isAnnounced(_ id: OperationID) throws -> Bool {
        try mode() == .local || head(id.device) >= id.seq
    }

    // MARK: Stored operations

    /// The bytes of a stored operation. Reading them needs the transaction to
    /// go on.
    func operation(_ id: OperationID, in table: OperationTable) throws -> ByteSource? {
        let key: [any SQLBindable] = [id.device, id.seq]
        guard let row = try db.row(
            "SELECT length, bytes FROM \(table.rawValue) WHERE device = ? AND seq = ?", key)
        else { return nil }
        let damaged = LogStoreError.damagedOperation(device: id.device, seq: id.seq)
        let length = Int(row.int(0))
        if let bytes = row[1].blob {
            guard bytes.count == length else { throw damaged }
            return ByteSource(bytes)
        }
        var chunks: [(n: Int64, range: Range<Int>)] = []
        var end = 0
        for chunk in try db.rows(
            "SELECT n, length(bytes) FROM \(table.chunks) WHERE device = ? AND seq = ? ORDER BY n",
            key)
        {
            chunks.append((chunk.int(0), end..<(end + Int(chunk.int(1)))))
            end = chunks.last!.range.upperBound
        }
        guard end == length else { throw damaged }
        return ByteSource(count: length) { [chunks, db] range in
            var bytes = Data(capacity: range.count)
            for (n, chunk) in chunks {
                let part = chunk.clamped(to: range)
                if part.isEmpty { continue }
                let row = try db.row(
                    """
                    SELECT substr(bytes, ?, ?) FROM \(table.chunks)
                    WHERE device = ? AND seq = ? AND n = ?
                    """,
                    [part.lowerBound - chunk.lowerBound + 1, part.count] + key + [n])
                bytes.append(row?.blob(0) ?? Data())
            }
            guard bytes.count == range.count else { throw damaged }
            return bytes
        }
    }

    func storeChunk(
        _ bytes: Data, n: Int64, of id: OperationID, in table: OperationTable
    ) throws {
        try db.run(
            "INSERT INTO \(table.chunks) (device, seq, n, bytes) VALUES (?, ?, ?, ?)",
            [id.device, id.seq, n, bytes])
    }

    /// Stores the row of an operation. Without `bytes`, they are in chunks.
    /// `timestamp` is nil unless the operation is valid, and only an
    /// operation in `deferred` has a reason.
    func storeRow(
        of id: OperationID, in table: OperationTable, timestamp: HLC?, length: Int, bytes: Data?,
        reason: String? = nil
    ) throws {
        var columns: [(String, any SQLBindable)] = [
            ("device", id.device), ("seq", id.seq),
            ("hlc_wall", timestamp.map { SQLValue.integer($0.wall) } ?? .null),
            ("hlc_counter", timestamp.map { SQLValue.uint(UInt64($0.counter)) } ?? .null),
            ("length", length), ("bytes", bytes.map(SQLValue.blob) ?? .null),
        ]
        if let reason { columns.append(("reason", reason)) }
        let names = columns.map(\.0).joined(separator: ", ")
        let places = columns.map { _ in "?" }.joined(separator: ", ")
        try db.run(
            "INSERT INTO \(table.rawValue) (\(names)) VALUES (\(places))", columns.map(\.1))
    }

    /// Stores a whole operation in place of the one with its id, if any.
    func store(
        _ source: ByteSource, of id: OperationID, in table: OperationTable, timestamp: HLC?,
        reason: String? = nil
    ) throws {
        try deleteOperation(id, in: table)
        let fits = source.count <= itemCap
        if !fits {
            for (n, start) in stride(from: 0, to: source.count, by: itemCap).enumerated() {
                try storeChunk(
                    try source.read(start..<min(start + itemCap, source.count)), n: Int64(n),
                    of: id, in: table)
            }
        }
        try storeRow(
            of: id, in: table, timestamp: timestamp, length: source.count,
            bytes: fits ? try source.read(0..<source.count) : nil, reason: reason)
    }

    func deleteOperation(_ id: OperationID, in table: OperationTable) throws {
        for name in [table.rawValue, table.chunks] {
            try db.run("DELETE FROM \(name) WHERE device = ? AND seq = ?", [id.device, id.seq])
        }
    }

    // MARK: Applying

    /// Applies one action, tagged `tag`, of a valid operation.
    func apply(
        _ action: LogAction, tag: ActionTag, timestamp: HLC, isImport: Bool
    ) throws {
        let key: [any SQLBindable] = [tag.device, tag.seq, tag.index]
        // The time of a change that isn't an import counts for its nodes.
        let time = isImport ? nil : timestamp
        switch action {
        case .addEdge(let edge):
            if try !isKilled(tag) {
                try db.run(
                    "INSERT INTO edge (device, seq, idx, s, l, o) VALUES (?, ?, ?, ?, ?, ?)",
                    key + [edge.source, edge.label, edge.sink])
            }
            try touch(edge.source, modified: time)
            try touch(edge.sink, modified: time)
        case .removeEdge(let edge, let removed):
            try kill(removed)
            try touch(edge.source, modified: time)
            try touch(edge.sink, modified: time)
        case .addNode(let node, let created, _):
            if try !isKilled(tag) {
                try db.run(
                    "INSERT INTO node (device, seq, idx, n) VALUES (?, ?, ?, ?)", key + [node])
            }
            let created = created.map { min($0, timestamp) }
            try touch(node, created: created ?? time, modified: time ?? created)
        case .removeNode(let node, let removed):
            try kill(removed)
            try touch(node, modified: time)
        case .setData(let node, let content, let replaces):
            // In this order, which matters only to a version that replaces
            // itself.
            try kill(replaces)
            if try !isKilled(tag) {
                var columns: [SQLValue] = [.null, .null, .null]
                if case .content(let hash, let size, let inline) = content {
                    columns = [hash.sqlValue, .uint(size), inline.map(SQLValue.blob) ?? .null]
                }
                try db.run(
                    """
                    INSERT INTO data
                      (device, seq, idx, n, hash, size, inline, hlc_wall, hlc_counter)
                    VALUES (?, ?, ?, ?, ?, ?, ?, ?, ?)
                    """,
                    key + [node] + columns + [timestamp.wall, UInt64(timestamp.counter)])
            }
            try touch(node, modified: time)
        }
    }

    private func isKilled(_ tag: ActionTag) throws -> Bool {
        try db.row(
            "SELECT 1 FROM tombstone WHERE device = ? AND seq = ? AND idx = ?",
            [tag.device, tag.seq, tag.index]) != nil
    }

    /// Kills each tag wherever it is, also one whose add hasn't arrived.
    private func kill(_ tags: [ActionTag]) throws {
        for tag in tags {
            let key: [any SQLBindable] = [tag.device, tag.seq, tag.index]
            for table in ["edge", "node", "data"] {
                try db.run("DELETE FROM \(table) WHERE device = ? AND seq = ? AND idx = ?", key)
            }
            try db.run("INSERT OR IGNORE INTO tombstone (device, seq, idx) VALUES (?, ?, ?)", key)
        }
    }

    /// Moves the node's creation time back and its modification time on, as
    /// far as these times say. The node gets a row also when they say nothing.
    private func touch(_ node: NodeID, created: HLC? = nil, modified: HLC?) throws {
        let old = try times(node)
        let new = NodeTimes(
            created: [old?.created, created].compactMap(\.self).min(),
            modified: [old?.modified, modified].compactMap(\.self).max())
        if new == old { return }
        let columns = [new.created, new.modified].flatMap { time -> [SQLValue] in
            time.map { [.integer($0.wall), .integer(Int64($0.counter))] } ?? [.null, .null]
        }
        try db.run("INSERT OR REPLACE INTO node_time VALUES (?, ?, ?, ?, ?)", [node] + columns)
    }

    // MARK: Reading the graph

    /// Nil if no applied change touched the node.
    func times(_ node: NodeID) throws -> NodeTimes? {
        guard let row = try db.row(
            """
            SELECT created_wall, created_counter, modified_wall, modified_counter
            FROM node_time WHERE n = ?
            """, [node])
        else { return nil }
        func time(_ column: Int) -> HLC? {
            row[column].int64.map {
                HLC(wall: $0, counter: UInt32(truncatingIfNeeded: row.uint(column + 1)))
            }
        }
        return NodeTimes(created: time(0), modified: time(2))
    }

    func nodeExists(_ node: NodeID) throws -> Bool {
        if node == .origin { return true }
        return try db.row(
            """
            SELECT EXISTS (SELECT 1 FROM node WHERE n = ?1)
                OR EXISTS (SELECT 1 FROM edge WHERE s = ?1)
                OR EXISTS (SELECT 1 FROM edge WHERE o = ?1)
                OR EXISTS (SELECT 1 FROM edge WHERE l = ?1)
                OR EXISTS (SELECT 1 FROM data WHERE n = ?1 AND hash IS NOT NULL)
            """, [node])?.int(0) == 1
    }

    func edgeTags(_ edge: LogEdge) throws -> [ActionTag] {
        try db.rows(
            "SELECT device, seq, idx FROM edge WHERE s = ? AND l = ? AND o = ?",
            [edge.source, edge.label, edge.sink]).map(Self.tag)
    }

    func nodeTags(_ node: NodeID) throws -> [ActionTag] {
        try db.rows("SELECT device, seq, idx FROM node WHERE n = ?", [node]).map(Self.tag)
    }

    /// The edges in which the node has this place.
    func edges(_ place: EdgePlace, _ node: NodeID) throws -> [LogEdge] {
        try db.rows(
            "SELECT DISTINCT s, l, o FROM edge WHERE \(place.rawValue) = ?", [node]
        ).map(Self.edge)
    }

    func dataVersions(_ node: NodeID) throws -> [DataVersion] {
        try db.rows(
            """
            SELECT device, seq, idx, hash, size, inline, hlc_wall, hlc_counter
            FROM data WHERE n = ? ORDER BY device, seq, idx
            """, [node]
        ).map { row in
            let hash = row[3].blob.flatMap(ContentHash.init(bytes:))
            return DataVersion(
                tag: Self.tag(row),
                content: hash.map {
                    .content(hash: $0, size: row.uint(4), inline: row[5].blob)
                } ?? .deleted,
                timestamp: HLC(
                    wall: row.int(6), counter: UInt32(truncatingIfNeeded: row.uint(7))))
        }
    }

    static func tag(_ row: SQLRow) -> ActionTag {
        ActionTag(
            device: DeviceID(uncheckedBytes: row.blob(0)), seq: row.uint(1), index: row.uint(2))
    }

    static func edge(_ row: SQLRow) -> LogEdge {
        // The tables hold only valid node ids.
        LogEdge(
            source: NodeID(row.text(0))!, label: NodeID(row.text(1))!, sink: NodeID(row.text(2))!)
    }
}
