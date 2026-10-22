import Foundation
@testable import GraphStore
import GraphSync
import Testing

/// The databases that one implementation wrote for the other's tests, in
/// docs/storage-sync-vectors/fixtures/ (see its README).
enum Fixtures {
    static let root = URL(filePath: #filePath)
        .deletingLastPathComponent()  // GraphSyncTests
        .deletingLastPathComponent()  // Tests
        .deletingLastPathComponent()  // GraphKit
        .deletingLastPathComponent()  // Nodal
        .deletingLastPathComponent()  // repository root
        .appending(path: "docs/storage-sync-vectors/fixtures")

    /// A fresh copy of the fixture's graph directory (`ge/synced`, say), to
    /// open: opening writes, and the fixture itself must stay as it is. The
    /// copy's database has another inode than the one its copy marker
    /// records, so it is a copy, which takes a new identity before it
    /// writes; `asOriginal` makes it the original.
    static func copy(_ name: String) throws -> URL {
        let source = root.appending(path: name)
        guard FileManager.default.fileExists(atPath: source.appending(path: "graph.sqlite3").path)
        else { throw FixtureMissing(path: source.path) }
        let copy = temporaryGraphDirectory(name.replacingOccurrences(of: "/", with: "-"))
        try FileManager.default.createDirectory(
            at: copy.deletingLastPathComponent(), withIntermediateDirectories: true)
        try FileManager.default.copyItem(at: source, to: copy)
        return copy
    }

    /// A copy of the fixture that is the original database: its copy marker
    /// is this machine's and the copy's file's, as if the program that wrote
    /// it had written it here.
    static func original(_ name: String) throws -> URL {
        let dir = try copy(name)
        let marker = try MachineIdentity.copyMarker(
            machine: try MachineIdentity.current(),
            databasePath: dir.appending(path: GraphStore.databaseFileName).path)
        try runSQL(dir, "UPDATE meta SET value = ? WHERE key = 'copy_marker'", blob: marker)
        return dir
    }

    /// Writes the graph directory `source` as the fixture `name` under
    /// `output`, for generate-graphkit.sh: its blobs, and its database as
    /// one file (`VACUUM INTO`, which reads a consistent state while the
    /// store is open), which the script then compacts.
    static func write(_ source: URL, as name: String, to output: URL) throws {
        let dest = output.appending(path: name)
        try FileManager.default.createDirectory(
            at: dest.deletingLastPathComponent(), withIntermediateDirectories: true)
        try FileManager.default.createDirectory(at: dest, withIntermediateDirectories: false)
        try FileManager.default.copyItem(
            at: source.appending(path: "blobs"), to: dest.appending(path: "blobs"))
        let db = try SQLiteConnection(
            path: source.appending(path: GraphStore.databaseFileName).path, create: false)
        let target = dest.appending(path: GraphStore.databaseFileName).path
        try db.run("VACUUM INTO ?", [target])
    }
}

struct FixtureMissing: Error, CustomStringConvertible {
    let path: String
    var description: String {
        "the fixture \(path) is missing (see docs/storage-sync-vectors/fixtures/README.md)"
    }
}

/// Rows of a query on the graph's database, through a connection of its
/// own, each value as text: integers in decimal, text as it is, blobs as
/// `x'<hex>'` and NULL as `NULL`.
func queryRows(_ dir: URL, _ sql: String) throws -> [[String]] {
    let db = try SQLiteConnection(
        path: dir.appending(path: GraphStore.databaseFileName).path, create: false)
    return try db.rows(sql).map { row in
        row.values.map { value in
            switch value {
            case .integer(let v): String(v)
            case .text(let v): v
            case .blob(let v): "x'\(v.hexString)'"
            case .null: "NULL"
            }
        }
    }
}

/// The tables of schema version 1 (docs/storage-sync.md), and their
/// indexes.
let schemaV1Tables: Set<String> = [
    "meta", "op", "version_vector", "edge", "node", "tombstone", "data", "deferred",
    "sync_state", "blob_want",
]
let schemaV1Indexes: Set<String> = ["edge_slo", "edge_los", "edge_ols", "node_n", "data_hash"]

/// Checks that the database has exactly the tables and indexes of schema
/// version 1 (each table STRICT and WITHOUT ROWID), and `user_version` 1.
func expectSchemaV1(_ dir: URL, sourceLocation: SourceLocation = #_sourceLocation) throws {
    let objects = try queryRows(
        dir, "SELECT type, name, sql FROM sqlite_master WHERE name NOT LIKE 'sqlite_%'")
    let tables = objects.filter { $0[0] == "table" }
    #expect(Set(tables.map { $0[1] }) == schemaV1Tables, sourceLocation: sourceLocation)
    for table in tables {
        #expect(table[2].hasSuffix("STRICT, WITHOUT ROWID"), "\(table[1])",
                sourceLocation: sourceLocation)
    }
    #expect(Set(objects.filter { $0[0] == "index" }.map { $0[1] }) == schemaV1Indexes,
            sourceLocation: sourceLocation)
    #expect(try queryRows(dir, "PRAGMA user_version") == [["1"]], sourceLocation: sourceLocation)
}

/// Every row of every table of the database, as `table|value|...` lines
/// (values as `queryRows` gives them), sorted, without the `meta` rows
/// named. Each device id given is written as its name wherever it occurs
/// (in id columns and inside encodings), so that databases that differ only
/// in a random device id dump the same.
func dump(
    _ dir: URL, exceptMeta: Set<String> = [], naming devices: [DeviceID: String] = [:]
) throws -> [String] {
    var lines: [String] = []
    for table in schemaV1Tables.sorted() {
        for row in try queryRows(dir, "SELECT * FROM \(table)") {
            if table == "meta", exceptMeta.contains(row[0]) { continue }
            var line = ([table] + row).joined(separator: "|")
            for (device, name) in devices {
                line = line.replacingOccurrences(of: device.hex, with: name)
            }
            lines.append(line)
        }
    }
    return lines.sorted()
}

/// The device id that the database records.
func recordedDevice(_ dir: URL) throws -> DeviceID {
    let rows = try queryRows(dir, "SELECT hex(value) FROM meta WHERE key = 'device_id'")
    return try #require(DeviceID(hex: rows.first?.first?.lowercased() ?? ""))
}

/// The node that the edge from the origin with this label leads to (the
/// fixtures' scenarios make each such label once).
func target(_ store: GraphStore, _ label: String) async throws -> String {
    let targets = try await store.outgoingEdges(of: NID.origin)
        .filter { $0.label.unicodeScalars.elementsEqual(label.unicodeScalars) }
        .map(\.sink)
    return try #require(Set(targets).count == 1 ? targets.first : nil, "\(label): \(targets)")
}

/// The content of the node's data, read from its blob and verified.
func content(_ store: GraphStore, _ n: String) async throws -> String? {
    guard let ref = try await store.data(of: n) else { return nil }
    return String(decoding: try store.blobs.read(ref.hash, verify: true), as: UTF8.self)
}

/// The segments in the remote, decoded, in the order of their keys.
func segments(_ remote: InMemoryObjectStore) async throws -> [Segment] {
    var result: [Segment] = []
    for key in await remote.segmentKeys() {
        result.append(try Segment.decode(try #require(await remote.object(key))))
    }
    return result
}
