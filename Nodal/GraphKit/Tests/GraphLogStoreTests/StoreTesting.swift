import Foundation
import GraphEncryption
import GraphLog
import GraphStore
import Synchronization
import Testing
@testable import GraphLogStore

/// A directory for the graphs of one test, which go when it ends.
final class Scratch: Sendable {
    let root = FileManager.default.temporaryDirectory
        .appending(path: "GraphLogStoreTests-\(UUID().uuidString)")
    let time = Mutex<Int64>(1_760_000_000_000)

    init() throws {
        try FileManager.default.createDirectory(at: root, withIntermediateDirectories: true)
    }

    deinit { try? FileManager.default.removeItem(at: root) }

    var options: LogStore.Options {
        LogStore.Options(
            now: { self.time.withLock { $0 } }, machineID: { Data(repeating: 7, count: 16) })
    }

    func advance(_ ms: Int64) { time.withLock { $0 += ms } }

    func store(
        _ name: String, mode: LogStore.Mode = .local, fullLog: Bool = true, itemCap: Int? = nil,
        graph: GraphID = testGraph
    ) throws -> LogStore {
        var options = options
        if let itemCap { options.itemCap = itemCap }
        return try LogStore.create(
            at: root.appending(path: name), mode: mode, graph: graph, keepsFullLog: fullLog,
            options: options)
    }
}

let testGraph = GraphID(hex: "000102030405060708090a0b0c0d0e0f")!

func node(_ n: Int) -> NodeID {
    let digits = String(n)
    return NodeID(String(repeating: "n", count: 12 - digits.count) + digits)!
}

func edge(_ source: Int, _ label: Int, _ sink: Int) -> LogEdge {
    LogEdge(source: node(source), label: node(label), sink: node(sink))
}

extension LogStore {
    /// The rows of the tables that are a function of the applied operations,
    /// with the tombstones that a device may not forget.
    func state() throws -> [String] {
        try [
            "edge", "node", "data", "node_time", "version_vector",
            """
            tombstone WHERE seq > coalesce(
              (SELECT v.seq FROM version_vector v WHERE v.device = tombstone.device), 0)
            """,
        ].flatMap { table in
            try db.rows("SELECT * FROM \(table)").map { "\(table.prefix(9)): \($0.values)" }.sorted()
        }
    }

    func syncState() throws -> [String: SQLValue] {
        Dictionary(uniqueKeysWithValues: try db.rows("SELECT key, value FROM sync_state")
            .map { ($0.text(0), $0[1]) })
    }

    func count(_ from: String) throws -> Int64 {
        try db.row("SELECT count(*) FROM \(from)")!.int(0)
    }

    /// Checks that the log gives back the tables, which are damaged first.
    func expectRebuilds(_ location: SourceLocation = #_sourceLocation) async throws {
        let before = try state() + allTombstones()
        try run(
            """
            UPDATE edge SET o = s; DELETE FROM node; DELETE FROM tombstone; DELETE FROM data;
            UPDATE node_time SET modified_wall = 1
            """)
        try await rebuildFromLog()
        #expect(try state() + allTombstones() == before, sourceLocation: location)
        #expect(try maintenance() == nil, sourceLocation: location)
        #expect(try count("sync_state WHERE key LIKE 'rebuild%'") == 0, sourceLocation: location)
    }

    private func allTombstones() throws -> [String] {
        try db.rows("SELECT * FROM tombstone").map { "\($0.values)" }
    }

    func run(_ sql: String) throws { try db.execute(sql) }

    func column(_ sql: String) throws -> [SQLValue] { try db.rows(sql).map { $0[0] } }

    /// Delivers these operations, which the device has announced through
    /// `head`, or through the last of them.
    @discardableResult
    func receive(
        _ operations: [Data], from device: DeviceID, at start: UInt64, head: UInt64? = nil
    ) async throws -> LogSegment.Verdict {
        let end = start + UInt64(operations.count) - 1
        try await setHead(head ?? end, of: device)
        let segment = LogSegment.encode(
            graph: try graphID(), device: device, start: start, operations: operations)
        return try await receive(segment: ByteSource(segment), of: device, seqs: start...end)
    }

    /// Delivers every operation that the other store wrote.
    func receiveAll(from other: LogStore) async throws {
        let device = try await other.deviceID()
        let operations = try await other.ownOperations()
        if operations.isEmpty { return }
        try await receive(operations, from: device, at: 1)
        try await applyWaitingChanges()
    }

    func ownOperations() throws -> [Data] {
        let device = try deviceID()
        var operations: [Data] = []
        while let bytes = try operation(
            OperationID(device: device, seq: UInt64(operations.count + 1)))
        {
            operations.append(bytes)
        }
        return operations
    }
}

let otherDevice = DeviceID(hex: "ffeeddccbbaa99887766554433221100")!

/// An operation of `otherDevice`.
func operation(
    _ seq: UInt64, wall: Int64 = 1_760_000_000_000, counter: UInt32 = 0, isImport: Bool = false,
    _ actions: [LogAction]
) throws -> Data {
    try LogOperation(
        id: OperationID(device: otherDevice, seq: seq),
        timestamp: HLC(wall: wall, counter: counter), isImport: isImport, actions: actions
    ).encoded()
}

/// An operation with other CBOR than version 1 allows or knows.
func rawOperation(_ seq: UInt64, _ changes: [UInt64: CBOR]) -> Data {
    CBOR.map(
        [
            0: .unsigned(1), 1: .bytes(otherDevice.bytes), 2: .unsigned(seq),
            3: .unsigned(1_760_000_000_000), 4: .unsigned(0), 5: .array([]),
        ].merging(changes) { $1 }
    ).encoded()
}
