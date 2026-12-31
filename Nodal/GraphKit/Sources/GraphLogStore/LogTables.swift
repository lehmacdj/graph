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
    /// The change that this database wrote last.
    func previous() throws -> Int64? {
        try db.row("SELECT value FROM meta WHERE key = 'previous'")?[0].int64
    }

    /// The versions of the node's data as this transaction sees them, for a
    /// later one to replace.
    func seenVersions(_ node: NodeID) throws -> SeenVersions {
        SeenVersions(tags: try dataVersions(node).map(\.tag))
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
        guard let row = try db.row("SELECT value FROM meta WHERE key = 'maintenance'") else {
            return nil
        }
        guard let maintenance = row[0].text.flatMap(Maintenance.init) else {
            throw GraphStoreError.unknownMaintenance(row[0].text ?? "\(row[0])")
        }
        return maintenance
    }

    /// Asked before the graph is used at all, so another value that is unknown doesn't matter.
    func isBeingRemoved() throws -> Bool {
        try db.row(
            "SELECT 1 FROM meta WHERE key = 'maintenance' AND value = ?",
            [Maintenance.removing.rawValue]) != nil
    }

    func setMaintenance(_ maintenance: Maintenance?) throws {
        if let maintenance {
            try setMeta("maintenance", maintenance.rawValue)
        } else {
            try db.run("DELETE FROM meta WHERE key = 'maintenance'")
        }
    }

    func syncState(_ key: String) throws -> SQLValue? {
        try db.row("SELECT value FROM sync_state WHERE key = ?", [key])?[0]
    }

    func setSyncState(_ key: String, _ value: any SQLBindable) throws {
        try db.run(
            "INSERT OR REPLACE INTO sync_state (key, value) VALUES (?, ?)", [key, value.sqlValue])
    }

    /// Nil also if the value can't be read.
    func json<T: Decodable>(_ key: String) throws -> T? {
        try syncState(key)?.text.flatMap { try? JSONDecoder().decode(T.self, from: Data($0.utf8)) }
    }

    func setJSON(_ key: String, _ value: some Encodable) throws {
        let encoder = JSONEncoder()
        encoder.outputFormatting = [.sortedKeys, .withoutEscapingSlashes]
        try setSyncState(key, String(decoding: try encoder.encode(value), as: UTF8.self))
    }

    /// Adds a one-off diagnostic, once, and keeps the latest 50.
    /// - Returns: false if it is there already.
    @discardableResult
    func addNotice(_ kind: NoticeKind, _ text: String) throws -> Bool {
        let notice = kind.line(text)
        var notices = try self.notices()
        guard !notices.contains(where: { $0.utf8.elementsEqual(notice.utf8) }) else {
            return false
        }
        notices.append(notice)
        try setSyncState(SyncStateKey.notices, notices.suffix(50).joined(separator: "\n"))
        return true
    }

    func dropNotices(_ kind: NoticeKind) throws {
        let kept = try notices().filter { !$0.hasPrefix(kind.rawValue + ": ") }
        try setSyncState(SyncStateKey.notices, kept.joined(separator: "\n"))
    }

    func notices() throws -> [String] {
        (try syncState(SyncStateKey.notices)?.text ?? "").split(separator: "\n").map(String.init)
    }

    // MARK: The log

    /// The number and state of the change with this id. One that the database
    /// doesn't know gets a row that only names it.
    func change(_ id: ChangeID) throws -> (n: Int64, state: ChangeState) {
        if let row = try db.row("SELECT n, state FROM change WHERE id = ?", [id]) {
            guard let state = ChangeState(rawValue: row.int(1)) else {
                throw LogStoreError.damagedChange(id.hex)
            }
            return (row.int(0), state)
        }
        let row = try db.row(
            "INSERT INTO change (id, state, not_sent) VALUES (?, ?, 0) RETURNING n",
            [id, ChangeState.named.rawValue])!
        return (row.int(0), .named)
    }

    func id(of change: Int64) throws -> ChangeID {
        guard let id = try db.row("SELECT id FROM change WHERE n = ?", [change])?[0].blob
            .flatMap(ChangeID.init(bytes:))
        else { throw LogStoreError.damagedChange("\(change)") }
        return id
    }

    /// The bytes of a stored change. Reading them needs the transaction to go
    /// on.
    func bytes(of change: Int64) throws -> ByteSource? {
        guard let row = try db.row("SELECT length, bytes, id FROM change WHERE n = ?", [change]),
            let length = row[0].int64.map(Int.init)
        else { return nil }
        let name = row[2].blob.flatMap(ChangeID.init(bytes:))?.hex ?? "\(change)"
        let bytes = try row[1].blob.map { ByteSource($0) } ?? parts(of: change, named: name)
        guard bytes.count == length else { throw LogStoreError.damagedChange(name) }
        return bytes
    }

    /// The bytes of a change that is too large for its row.
    /// - Parameter name: what an error calls it.
    func parts(of change: Int64, named name: String) throws -> ByteSource {
        var parts: [(part: Int64, range: Range<Int>)] = []
        var end = 0
        for row in try db.rows(
            "SELECT part, length(bytes) FROM change_part WHERE change = ? ORDER BY part", [change])
        {
            parts.append((row.int(0), end..<(end + Int(row.int(1)))))
            end = parts.last!.range.upperBound
        }
        return ByteSource(count: end) { [parts, db] range in
            var bytes = Data(capacity: range.count)
            for (part, place) in parts {
                let wanted = place.clamped(to: range)
                if wanted.isEmpty { continue }
                let row = try db.row(
                    "SELECT substr(bytes, ?, ?) FROM change_part WHERE change = ? AND part = ?",
                    [wanted.lowerBound - place.lowerBound + 1, wanted.count, change, part])
                bytes.append(row?.blob(0) ?? Data())
            }
            guard bytes.count == range.count else { throw LogStoreError.damagedChange(name) }
            return bytes
        }
    }

    /// Stores the bytes of a change that was only named.
    func store(_ source: ByteSource, of change: Int64) throws {
        let fits = source.count <= itemCap
        if !fits {
            for (part, start) in stride(from: 0, to: source.count, by: itemCap).enumerated() {
                try storePart(
                    try source.read(start..<min(start + itemCap, source.count)), Int64(part),
                    of: change)
            }
        }
        try db.run(
            "UPDATE change SET length = ?, bytes = ? WHERE n = ?",
            [
                source.count, fits ? SQLValue.blob(try source.read(0..<source.count)) : .null,
                change,
            ])
    }

    func storePart(_ bytes: Data, _ part: Int64, of change: Int64) throws {
        try db.run(
            "INSERT INTO change_part (change, part, bytes) VALUES (?, ?, ?)", [change, part, bytes])
    }

    func part(_ part: Int64, of change: Int64) throws -> Data {
        try db.row(
            "SELECT bytes FROM change_part WHERE change = ? AND part = ?", [change, part])!.blob(0)
    }

    /// Records what became of a change, with what a valid one says. An applied
    /// one, also one that applies as nothing, needs no tombstones any more.
    func setState(
        _ state: ChangeState, of change: Int64, _ header: OperationHeader? = nil,
        device: DeviceID? = nil
    ) throws {
        try db.run(
            """
            UPDATE change SET state = ?, previous = ?, device = ?, hlc_wall = ?, hlc_counter = ?
            WHERE n = ?
            """,
            [
                state.rawValue,
                try (header?.previous).map { SQLValue.integer(try self.change($0).n) } ?? .null,
                (header?.device ?? device).map { SQLValue.blob($0.bytes) } ?? .null,
                (header?.timestamp).map { SQLValue.integer($0.wall) } ?? .null,
                (header?.timestamp).map { SQLValue.uint(UInt64($0.counter)) } ?? .null,
                change,
            ])
        if state == .applied || state == .invalid {
            try db.run("DELETE FROM tombstone WHERE change = ?", [change])
        }
    }

    /// Records that this device has read the segment of this name.
    func recordRead(
        _ positions: ClosedRange<UInt64>, _ tag: TagPrefix, of device: DeviceID, changes: [Int64]
    ) throws {
        // The assignment changes nothing: without one, a row that is there isn't returned.
        let n = try db.row(
            """
            INSERT INTO segment (device, first, last, tag) VALUES (?, ?, ?, ?)
            ON CONFLICT (device, last, first, tag) DO UPDATE SET tag = tag RETURNING n
            """, [device, positions.lowerBound, positions.upperBound, tag.bytes])!.int(0)
        for change in changes {
            try db.run(
                "INSERT OR IGNORE INTO segment_change (segment, change) VALUES (?, ?)", [n, change])
        }
    }

    /// What a list of tags calls these, in the change with this number.
    func names(of tags: [LocalTag], in change: Int64?) throws -> [ActionTag] {
        var last: (change: Int64, id: ChangeID)?
        return try tags.map { tag in
            if tag.change == change { return .own(tag.index) }
            if last?.change != tag.change { last = (tag.change, try id(of: tag.change)) }
            return .other(last!.id, tag.index)
        }
    }

    /// Refuses an action of this program's own change that lists a tag of
    /// another fact that is live, or of a change that isn't applied here. Every
    /// device would kill that tag, so a bug could delete something unrelated. A
    /// tag that is no longer live passes, since a user may save over a version
    /// that was replaced meanwhile.
    /// - Parameter change: the number of the change being written, if it has one.
    func checkTags(of action: LogAction, in change: Int64?) throws {
        let tags: [ActionTag]
        let fact: [any SQLBindable]
        let none = SQLValue.null
        switch action {
        case .addEdge, .addNode: return
        case .removeEdge(let edge, let removed):
            (tags, fact) = (removed, [edge.source, edge.label, edge.sink, none, none])
        case .removeNode(let node, let removed):
            (tags, fact) = (removed, [none, none, none, node, none])
        case .setData(let node, _, let replaces):
            (tags, fact) = (replaces, [none, none, none, none, node])
        }
        for tag in tags {
            let row =
                switch tag {
                case .own(let index):
                    try db.row(
                        Self.isOfAnotherFact("n"),
                        [change.map(SQLValue.integer) ?? .null, index] + fact)
                case .other(let id, let index):
                    try db.row(Self.isOfAnotherFact("id"), [id, index] + fact)
                }
            guard let row else {
                throw LogStoreError.wroteWrongTag(
                    reason: "it lists a tag of a change that isn't applied here, \(tag)")
            }
            guard row.int(0) == 0 else {
                throw LogStoreError.wroteWrongTag(
                    reason: "it would remove something that it doesn't name, \(tag)")
            }
        }
    }

    /// Whether the tag is of a live fact other than the given one: an edge, a
    /// node or a node's data, with NULL for the others. No row if its change,
    /// which the column names, isn't applied.
    private static func isOfAnotherFact(_ column: String) -> String {
        """
        SELECT EXISTS (SELECT 1 FROM edge
              WHERE change = c.n AND idx = ?2 AND (s, l, o) IS NOT (?3, ?4, ?5))
            OR EXISTS (SELECT 1 FROM node WHERE change = c.n AND idx = ?2 AND n IS NOT ?6)
            OR EXISTS (SELECT 1 FROM data WHERE change = c.n AND idx = ?2 AND n IS NOT ?7)
        FROM change c WHERE c.\(column) = ?1 AND c.state = 3
        """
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

    /// When the nodes that share an edge with this one were last changed, if that
    /// is known.
    func neighborsModified(_ node: NodeID) throws -> [NodeID: HLC] {
        let rows = try db.rows(
            """
            SELECT n, modified_wall, modified_counter FROM node_time
            WHERE modified_wall IS NOT NULL AND n IN
              (SELECT o FROM edge WHERE s = ?1 UNION SELECT s FROM edge WHERE o = ?1)
            """, [node])
        return Dictionary(uniqueKeysWithValues: try rows.map { row in
            let counter = UInt32(truncatingIfNeeded: row.uint(2))
            return (try row.node(0), HLC(wall: row.int(1), counter: counter))
        })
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

    func edgeTags(_ edge: LogEdge) throws -> [LocalTag] {
        try db.rows(
            "SELECT change, idx FROM edge WHERE s = ? AND l = ? AND o = ?",
            [edge.source, edge.label, edge.sink]).map(Self.tag)
    }

    func nodeTags(_ node: NodeID) throws -> [LocalTag] {
        try db.rows("SELECT change, idx FROM node WHERE n = ?", [node]).map(Self.tag)
    }

    /// The edges in which the node has this place.
    func edges(_ place: EdgePlace, _ node: NodeID) throws -> [LogEdge] {
        try db.rows(
            "SELECT DISTINCT s, l, o FROM edge WHERE \(place.rawValue) = ?", [node]
        ).map(Self.edge)
    }

    /// In the order of the changes, which is the same on every device
    /// (**permanent**).
    func dataVersions(_ node: NodeID) throws -> [DataVersion] {
        try db.rows(
            """
            SELECT change, idx, hash, size, inline, hlc_wall, hlc_counter, device
            FROM data JOIN change ON change.n = data.change
            WHERE data.n = ? ORDER BY hlc_wall, hlc_counter, id, idx
            """, [node]
        ).map(Self.dataVersion)
    }

    /// Those of each of these nodes that has any, in no order. The nodes are named as they were
    /// asked for: what a damaged index has in the place of an id may be none.
    func dataVersions(of nodes: Set<NodeID>) throws -> [NodeID: [DataVersion]] {
        var versions: [NodeID: [DataVersion]] = [:]
        versions.reserveCapacity(nodes.count)
        try db.forEach(
            """
            SELECT change, idx, hash, size, inline, hlc_wall, hlc_counter, device, wanted.value
            FROM json_each(?) wanted CROSS JOIN data ON data.n = wanted.value
              JOIN change ON change.n = data.change
            """, [Self.list(nodes)]
        ) { versions[try $0.node(8), default: []].append(Self.dataVersion($0)) }
        return versions
    }

    private static func dataVersion(_ row: SQLRow) -> DataVersion {
        let hash = row[2].blob.flatMap(ContentHash.init(bytes:))
        return DataVersion(
            tag: tag(row),
            content: hash.map {
                .content(hash: $0, size: row.uint(3), inline: row[4].blob)
            } ?? .deleted,
            timestamp: HLC(wall: row.int(5), counter: UInt32(truncatingIfNeeded: row.uint(6))),
            device: DeviceID(uncheckedBytes: row.blob(7)))
    }

    /// For `json_each`.
    static func list(_ nodes: Set<NodeID>) throws -> String {
        String(decoding: try JSONEncoder().encode(nodes.map(\.text)), as: UTF8.self)
    }

    /// Whether a current version, of any node, promises that this blob is in the bucket.
    func isBlobOfVersion(_ hash: ContentHash) throws -> Bool {
        try db.row("SELECT 1 FROM data WHERE hash = ? AND inline IS NULL LIMIT 1", [hash]) != nil
    }

    static func tag(_ row: SQLRow) -> LocalTag {
        LocalTag(change: row.int(0), index: row.uint(1))
    }

    static func edge(_ row: SQLRow) throws -> LogEdge {
        LogEdge(source: try row.node(0), label: try row.node(1), sink: try row.node(2))
    }
}

extension SQLRow {
    /// No program writes anything else than a node id, but damage can.
    func node(_ index: Int) throws -> NodeID {
        guard let node = NodeID(text(index)) else {
            throw LogStoreError.damagedDatabase(
                "it has \"\(text(index).prefix(100))\" where a node id belongs", code: "invalid-row")
        }
        return node
    }
}
