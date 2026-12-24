import Foundation
import GraphEncryption
import GraphLog
import GraphStore

/// Applies the actions of one valid change to the tables, in order. Changes
/// that are written here and received ones are applied by the same code, so the
/// tables mean the same however they came
/// (docs/storage-sync-next/writing-and-applying-changes.md, The steps).
struct ChangeApplier {
    private let tables: LogTables
    private var db: SQLiteConnection { tables.db }
    let change: Int64
    private let timestamp: HLC
    private let isImport: Bool
    /// Whether a removal of something in this change came before it.
    private let hasTombstones: Bool
    /// The change that the last tag named, since many in a row name the same.
    private var last: (id: ChangeID, n: Int64, isSettled: Bool)?

    init(_ change: Int64, timestamp: HLC, isImport: Bool, tables: LogTables) throws {
        self.tables = tables
        self.change = change
        self.timestamp = timestamp
        self.isImport = isImport
        hasTombstones = try tables.db.row(
            "SELECT 1 FROM tombstone WHERE change = ? LIMIT 1", [change]) != nil
    }

    mutating func apply(_ action: LogAction, index: UInt64) throws {
        let key: [any SQLBindable] = [change, index]
        // The time of a change that isn't an import counts for its nodes.
        let time = isImport ? nil : timestamp
        switch action {
        case .addEdge(let edge):
            if try !isKilled(index) {
                try db.run(
                    "INSERT INTO edge (change, idx, s, l, o) VALUES (?, ?, ?, ?, ?)",
                    key + [edge.source, edge.label, edge.sink])
            }
            try touch(edge.source, modified: time)
            try touch(edge.sink, modified: time)
        case .removeEdge(let edge, let removed):
            try kill(removed)
            try touch(edge.source, modified: time)
            try touch(edge.sink, modified: time)
        case .addNode(let node, let created, _):
            if try !isKilled(index) {
                try db.run("INSERT INTO node (change, idx, n) VALUES (?, ?, ?)", key + [node])
            }
            let created = created.map { min($0, timestamp) }
            try touch(node, created: created ?? time, modified: time ?? created)
        case .removeNode(let node, let removed):
            try kill(removed)
            try touch(node, modified: time)
        case .setData(let node, let content, let replaces):
            try kill(replaces)
            if try !isKilled(index) {
                var columns: [SQLValue] = [.null, .null, .null]
                if case .content(let hash, let size, let inline) = content {
                    columns = [hash.sqlValue, .uint(size), inline.map(SQLValue.blob) ?? .null]
                }
                try db.run(
                    "INSERT INTO data (change, idx, n, hash, size, inline) VALUES (?, ?, ?, ?, ?, ?)",
                    key + [node] + columns)
            }
            try touch(node, modified: time)
        }
    }

    private func isKilled(_ index: UInt64) throws -> Bool {
        guard hasTombstones else { return false }
        return try db.row(
            "SELECT 1 FROM tombstone WHERE change = ? AND idx = ?", [change, index]) != nil
    }

    /// Kills each tag wherever it is. If its change may still apply, a tombstone
    /// keeps it dead. A change's own tags need none, since what they name has
    /// been applied before.
    private mutating func kill(_ tags: [ActionTag]) throws {
        for tag in tags {
            let key: [any SQLBindable]
            var needsTombstone = false
            switch tag {
            case .own(let index): key = [change, index]
            case .other(let id, let index):
                if last?.id != id {
                    let (n, state) = try tables.change(id)
                    last = (id, n, state == .applied || state == .invalid)
                }
                key = [last!.n, index]
                needsTombstone = !last!.isSettled
            }
            for table in ["edge", "node", "data"] {
                try db.run("DELETE FROM \(table) WHERE change = ? AND idx = ?", key)
            }
            if needsTombstone {
                try db.run("INSERT OR IGNORE INTO tombstone (change, idx) VALUES (?, ?)", key)
            }
        }
    }

    /// Moves the node's creation time back and its modification time on, as
    /// far as these times say. The node gets a row also when they say nothing.
    private func touch(_ node: NodeID, created: HLC? = nil, modified: HLC?) throws {
        let old = try tables.times(node)
        let new = NodeTimes(
            created: [old?.created, created].compactMap(\.self).min(),
            modified: [old?.modified, modified].compactMap(\.self).max())
        if new == old { return }
        let columns = [new.created, new.modified].flatMap { time -> [SQLValue] in
            time.map { [.integer($0.wall), .integer(Int64($0.counter))] } ?? [.null, .null]
        }
        try db.run("INSERT OR REPLACE INTO node_time VALUES (?, ?, ?, ?, ?)", [node] + columns)
    }
}
