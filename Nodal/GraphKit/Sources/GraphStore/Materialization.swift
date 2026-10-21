import Foundation

/// SQL access to the materialized tables and metadata, used inside
/// transactions by local writes, remote application and rebuilds alike, so
/// that the tables have one meaning however they were written.
struct GraphTables {
    let db: SQLiteConnection

    // MARK: Metadata

    func meta(_ key: String) throws -> SQLValue? {
        try db.row("SELECT value FROM meta WHERE key = ?", [key])?[0]
    }

    func setMeta(_ key: String, _ value: any SQLBindable) throws {
        try db.run("INSERT OR REPLACE INTO meta (key, value) VALUES (?, ?)", [key, value.sqlValue])
    }

    func requiredMeta(_ key: String) throws -> SQLValue {
        guard let value = try meta(key) else { throw GraphStoreError.missingMetadata(key: key) }
        return value
    }

    func mode() throws -> GraphStore.Mode {
        guard let text = try requiredMeta("mode").text, let mode = GraphStore.Mode(rawValue: text)
        else { throw GraphStoreError.missingMetadata(key: "mode") }
        return mode
    }

    func clock() throws -> HLC {
        let wall = try requiredMeta("hlc_wall").uint64 ?? 0
        let counter = try requiredMeta("hlc_counter").uint64 ?? 0
        return HLC(wall: wall, counter: UInt32(truncatingIfNeeded: counter))
    }

    func setClock(_ hlc: HLC) throws {
        try setMeta("hlc_wall", hlc.wall)
        try setMeta("hlc_counter", UInt64(hlc.counter))
    }

    func nextSeq() throws -> UInt64 {
        try requiredMeta("next_seq").uint64 ?? 1
    }

    // MARK: Version vector

    func versionVector(_ device: DeviceID) throws -> UInt64 {
        try db.row("SELECT seq FROM version_vector WHERE device = ?", [device])?.uint(0) ?? 0
    }

    func setVersionVector(_ device: DeviceID, _ seq: UInt64) throws {
        try db.run(
            "INSERT OR REPLACE INTO version_vector (device, seq) VALUES (?, ?)", [device, seq])
    }

    // MARK: Reads

    func edgeTags(_ e: GraphEdge) throws -> [ActionTag] {
        try db.rows(
            "SELECT device, seq, idx FROM edge WHERE s = ? AND l = ? AND o = ?",
            [e.source, e.label, e.sink]
        ).map(tag)
    }

    func nodeTags(_ n: String) throws -> [ActionTag] {
        try db.rows("SELECT device, seq, idx FROM node WHERE n = ?", [n]).map(tag)
    }

    /// A node exists if it is the origin, has a live node tag, is an
    /// endpoint of a live edge, or has data.
    func nodeExists(_ n: String) throws -> Bool {
        if n == NID.origin { return true }
        return try db.row(
            """
            SELECT EXISTS (SELECT 1 FROM node WHERE n = ?1)
                OR EXISTS (SELECT 1 FROM edge WHERE s = ?1)
                OR EXISTS (SELECT 1 FROM edge WHERE o = ?1)
                OR EXISTS (SELECT 1 FROM data WHERE n = ?1 AND hash IS NOT NULL)
            """, [n])?.int(0) == 1
    }

    func outgoing(_ n: String) throws -> [GraphEdge] {
        try db.rows("SELECT DISTINCT s, l, o FROM edge WHERE s = ?", [n]).map(edge)
    }

    func incoming(_ n: String) throws -> [GraphEdge] {
        try db.rows("SELECT DISTINCT s, l, o FROM edge WHERE o = ?", [n]).map(edge)
    }

    /// The node's data, nil if it has none.
    func data(_ n: String) throws -> BlobRef? {
        guard let row = try db.row("SELECT hash, size FROM data WHERE n = ?", [n]),
            let bytes = row[0].blob, let hash = BlobHash(bytes: bytes)
        else { return nil }
        return BlobRef(hash: hash, size: row.uint(1))
    }

    func nodes(withData hash: BlobHash) throws -> [String] {
        try db.rows("SELECT n FROM data WHERE hash = ?", [hash]).map { $0.text(0) }
    }

    func tag(_ row: SQLRow) -> ActionTag {
        ActionTag(device: DeviceID(uncheckedBytes: row.blob(0)), seq: row.uint(1), index: row.uint(2))
    }

    func edge(_ row: SQLRow) -> GraphEdge {
        GraphEdge(source: row.text(0), label: row.text(1), sink: row.text(2))
    }

    // MARK: Applying actions

    func isTombstoned(_ tag: ActionTag) throws -> Bool {
        try db.row(
            "SELECT 1 FROM tombstone WHERE device = ? AND seq = ? AND idx = ?",
            [tag.device, tag.seq, tag.index]) != nil
    }

    /// Kills each tag wherever it is (edge or node table) and tombstones it.
    private func kill(_ tags: [ActionTag]) throws {
        for tag in tags {
            let arguments: [any SQLBindable] = [tag.device, tag.seq, tag.index]
            try db.run("DELETE FROM edge WHERE device = ? AND seq = ? AND idx = ?", arguments)
            try db.run("DELETE FROM node WHERE device = ? AND seq = ? AND idx = ?", arguments)
            try db.run(
                "INSERT OR IGNORE INTO tombstone (device, seq, idx) VALUES (?, ?, ?)", arguments)
        }
    }

    /// Applies one action of the operation stamped `timestamp`, the action
    /// being at position `tag.index`.
    func apply(_ action: GraphAction, tag: ActionTag, timestamp: Timestamp) throws {
        switch action {
        case .addEdge(let e):
            guard try !isTombstoned(tag) else { return }
            try db.run(
                "INSERT OR IGNORE INTO edge (device, seq, idx, s, l, o) VALUES (?, ?, ?, ?, ?, ?)",
                [tag.device, tag.seq, tag.index, e.source, e.label, e.sink])
        case .addNode(let n):
            guard try !isTombstoned(tag) else { return }
            try db.run(
                "INSERT OR IGNORE INTO node (device, seq, idx, n) VALUES (?, ?, ?, ?)",
                [tag.device, tag.seq, tag.index, n])
        case .removeEdge(_, let removed), .removeNode(_, let removed):
            try kill(removed)
        case .setData(let n, let blob):
            if let row = try db.row(
                "SELECT hlc_wall, hlc_counter, device, idx FROM data WHERE n = ?", [n])
            {
                let current = (
                    Timestamp(
                        hlc: HLC(wall: row.uint(0), counter: UInt32(truncatingIfNeeded: row.uint(1))),
                        device: DeviceID(uncheckedBytes: row.blob(2))),
                    row.uint(3))
                // Equal too, so that applying a kept operation again fills in
                // what an older version ignored.
                guard (timestamp, tag.index) >= current else { return }
            }
            try db.run(
                """
                INSERT OR REPLACE INTO data (n, hash, size, hlc_wall, hlc_counter, device, idx)
                VALUES (?, ?, ?, ?, ?, ?, ?)
                """,
                [
                    n, blob.map { SQLValue.blob($0.hash.bytes) } ?? .null,
                    blob.map { SQLValue.uint($0.size) } ?? .null,
                    timestamp.hlc.wall, UInt64(timestamp.hlc.counter), timestamp.device,
                    tag.index,
                ])
        case .unknown:
            return
        }
    }

    func apply(_ op: GraphOperation) throws {
        for (index, action) in op.actions.enumerated() {
            try apply(action, tag: op.tag(forActionAt: index), timestamp: op.timestamp)
        }
    }

    func maintenance() throws -> Maintenance? {
        guard let value = try meta("maintenance"), case .text(let text) = value else {
            return nil
        }
        guard let maintenance = Maintenance(rawValue: text) else {
            throw GraphStoreError.unknownMaintenance(text)
        }
        return maintenance
    }

    func setMaintenance(_ maintenance: Maintenance?) throws {
        try setMeta("maintenance", maintenance.map { SQLValue.text($0.rawValue) } ?? .null)
    }

    func deviceID() throws -> DeviceID {
        guard let device = try requiredMeta("device_id").blob.flatMap(DeviceID.init(bytes:))
        else { throw GraphStoreError.missingMetadata(key: "device_id") }
        return device
    }

    func graphID() throws -> GraphID {
        guard let graph = try requiredMeta("graph_id").blob.flatMap(GraphID.init(bytes:))
        else { throw GraphStoreError.missingMetadata(key: "graph_id") }
        return graph
    }

    func syncValue(_ key: String) throws -> SQLValue? {
        try db.row("SELECT value FROM sync_state WHERE key = ?", [key])?[0]
    }

    func syncInteger(_ key: String) throws -> Int64? { try syncValue(key)?.int64 }

    func setSyncValue(_ key: String, _ value: SQLValue?) throws {
        if let value {
            try db.run("INSERT OR REPLACE INTO sync_state (key, value) VALUES (?, ?)", [key, value])
        } else {
            try db.run("DELETE FROM sync_state WHERE key = ?", [key])
        }
    }

    // MARK: Notices

    static let maximumNotices = 50

    func notices() throws -> [String] {
        (try syncValue(SyncStateKey.notices)?.text ?? "")
            .split(separator: "\n").map(String.init)
    }

    /// Adds a notice unless it is there already, keeping the latest
    /// `maximumNotices`. Returns whether it was added.
    @discardableResult
    func addNotice(_ kind: NoticeKind, _ text: String) throws -> Bool {
        let line = "\(kind.rawValue): "
            + text.split(whereSeparator: \.isNewline).joined(separator: " ")
        var lines = try notices()
        guard !lines.contains(where: { $0.utf8.elementsEqual(line.utf8) }) else { return false }
        lines.append(line)
        try setNotices(lines.suffix(Self.maximumNotices))
        return true
    }

    /// Removes the notices of a kind. Returns whether there were any.
    @discardableResult
    func removeNotices(_ kind: NoticeKind) throws -> Bool {
        let lines = try notices()
        let kept = lines.filter { !$0.hasPrefix(kind.rawValue + ": ") }
        guard kept.count < lines.count else { return false }
        try setNotices(kept)
        return true
    }

    private func setNotices(_ lines: some Collection<String>) throws {
        try setSyncValue(
            SyncStateKey.notices, lines.isEmpty ? nil : .text(lines.joined(separator: "\n")))
    }

    func uploadedSeq() throws -> UInt64 {
        UInt64(clamping: try syncInteger(SyncStateKey.uploadedSeq) ?? 0)
    }

    func clearMaterialized() throws {
        try db.execute(
            "DELETE FROM edge; DELETE FROM node; DELETE FROM tombstone; DELETE FROM data;")
    }
}
