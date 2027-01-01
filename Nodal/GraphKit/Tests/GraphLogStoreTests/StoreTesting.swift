import Foundation
import GraphEncryption
import GraphLog
import GraphStore
import Synchronization
import Testing
@testable import GraphLogStore

/// The vectors in a file of docs/storage-sync-vectors, on which `ge` must agree.
func readVectors<Vectors: Decodable>(_ name: String) -> Vectors {
    var url = URL(filePath: #filePath)
    for _ in 0..<5 { url.deleteLastPathComponent() }
    url.append(path: "docs/storage-sync-vectors/\(name)")
    return try! JSONDecoder().decode(Vectors.self, from: Data(contentsOf: url))
}

/// A directory for the graphs of one test, which go when it ends, unless it has
/// a name and `GRAPHS_TO_KEEP` is the path of a directory: then it is a new one
/// in there and stays.
final class Scratch: Sendable {
    let root: URL
    private let isKept: Bool
    let time = Mutex<Int64>(1_760_000_000_000)

    init(_ name: String? = nil) throws {
        let kept = ProcessInfo.processInfo.environment["GRAPHS_TO_KEEP"]
        if let name, let kept {
            root = URL(filePath: kept).appending(path: name)
            isKept = true
        } else {
            root = FileManager.default.temporaryDirectory
                .appending(path: "GraphLogStoreTests-\(UUID().uuidString)")
            isKept = false
        }
        guard !FileManager.default.fileExists(atPath: root.path) else {
            throw GraphStoreError.alreadyExists(root)
        }
        try FileManager.default.createDirectory(at: root, withIntermediateDirectories: true)
    }

    deinit { if !isKept { try? FileManager.default.removeItem(at: root) } }

    var options: LogStore.Options {
        LogStore.Options(now: { self.time.withLock { $0 } }, zone: { _ in 540 }, program: "test 1")
    }

    func advance(_ ms: Int64) { time.withLock { $0 += ms } }

    func store(
        _ name: String, mode: LogStore.Mode = .local, itemCap: Int? = nil,
        graph: GraphID = testGraph
    ) throws -> LogStore {
        var options = options
        if let itemCap { options.itemCap = itemCap }
        return try LogStore.create(
            at: root.appending(path: name), mode: mode, graph: graph,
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
    /// The rows of the tables that are a function of the changes, with ids in
    /// place of the numbers, which differ between databases.
    func state() throws -> [String] {
        try [
            """
            SELECT 'change', hex(c.id), c.state, hex(p.id), hex(c.device), c.hlc_wall,
              c.hlc_counter, c.length
            FROM change c LEFT JOIN change p ON p.n = c.previous
            """,
            "SELECT 'edge', hex(id), idx, s, l, o FROM edge JOIN change c ON c.n = change",
            "SELECT 'node', hex(id), idx, node.n FROM node JOIN change c ON c.n = change",
            """
            SELECT 'data', hex(id), idx, data.n, hex(hash), size, hex(inline)
            FROM data JOIN change c ON c.n = change
            """,
            "SELECT 'tombstone', hex(id), idx FROM tombstone JOIN change c ON c.n = change",
            "SELECT 'node_time', * FROM node_time",
        ].flatMap { query in try db.rows(query).map { "\($0.values)" }.sorted() }
    }

    func count(_ from: String) throws -> Int64 {
        try db.row("SELECT count(*) FROM \(from)")!.int(0)
    }

    /// Checks that the log gives back the tables, which are damaged first.
    func expectRebuilds(_ location: SourceLocation = #_sourceLocation) async throws {
        let before = try state()
        try run(
            """
            UPDATE edge SET o = s; DELETE FROM node; DELETE FROM tombstone; DELETE FROM data;
            UPDATE node_time SET modified_wall = 1
            """)
        try await rebuildFromLog()
        #expect(try state() == before, sourceLocation: location)
        #expect(try maintenance() == nil, sourceLocation: location)
    }

    /// How many statements reading the node takes.
    func statementsOfView(of node: NodeID) throws -> Int {
        let before = db.statementsRun
        _ = try view(of: node)
        return db.statementsRun - before
    }

    /// How many statements it takes to record that the file is of no use.
    func statementsOfFailure(of hash: ContentHash, _ error: String) async throws -> Int {
        let before = db.statementsRun
        try await recordFailure(of: hash, error, isUnusable: true)
        return db.statementsRun - before
    }

    func run(_ sql: String) throws { try db.execute(sql) }

    func lacksNumbers() throws -> Bool { try tables.lacksNumbers() }

    func column(_ sql: String) throws -> [SQLValue] { try db.rows(sql).map { $0[0] } }

    func rows(_ sql: String) throws -> [[SQLValue]] { try db.rows(sql).map(\.values) }

    /// Delivers a segment of these changes.
    @discardableResult
    func receive(
        _ changes: [Data], from device: DeviceID = otherDevice, at first: UInt64 = 1
    ) async throws -> LogSegment.Verdict {
        let positions = first...(first + UInt64(max(changes.count, 1)) - 1)
        let segment = LogSegment.encode(
            graph: try graphID(), device: device, positions: positions, operations: changes)
        return try await receive(
            segment: ByteSource(segment), of: device, positions: positions, tag: testTag(segment))
    }

    /// Delivers every change that the other store wrote.
    func receiveAll(from other: LogStore) async throws {
        let changes = try await other.ownChanges()
        if !changes.isEmpty {
            try await receive(changes, from: try await other.deviceID())
        }
    }

    /// The changes of this device, in the order in which it wrote them.
    func ownChanges() throws -> [Data] {
        try db.rows("SELECT n FROM change WHERE device = ? ORDER BY n", [try deviceID()]).map {
            let bytes = try tables.bytes(of: $0.int(0))!
            return try bytes.read(0..<bytes.count)
        }
    }

    /// Expects that a rebuild refuses for this reason.
    func expectRefusal(
        _ reason: LogStoreError, isUnfinished: Bool = false,
        _ location: SourceLocation = #_sourceLocation
    ) async {
        await #expect(sourceLocation: location) {
            try await rebuildFromLog()
        } throws: {
            guard case LogStoreError.rebuildRefused(let because, let refusal) = $0 else {
                return false
            }
            return because == "\(reason)" && refusal.isUnfinished == isUnfinished
        }
    }

    func states() throws -> [Int64] {
        try column("SELECT state FROM change ORDER BY n").map { $0.int64! }
    }
}

/// Not the tag that a key would give.
func testTag(_ segment: Data) -> TagPrefix {
    TagPrefix(uncheckedBytes: Data(ContentHash(of: segment).bytes.prefix(16)))
}

func testDevice(_ number: UInt8) -> DeviceID {
    DeviceID(uncheckedBytes: Data(repeating: number, count: 16))
}

let otherDevice = DeviceID(hex: "ffeeddccbbaa99887766554433221100")!

/// An operation of a device.
func operation(
    device: DeviceID = otherDevice, wall: Int64 = 1_760_000_000_000, counter: UInt32 = 0,
    previous: ChangeID? = nil, isImport: Bool = false, _ actions: [LogAction]
) throws -> Data {
    try LogOperation(
        device: device, previous: previous, timestamp: HLC(wall: wall, counter: counter),
        isImport: isImport, program: "test 2", zone: -300, actions: actions
    ).encoded()
}

/// An operation with other CBOR than version 1 allows or knows.
func rawOperation(_ changes: [UInt64: CBOR]) -> Data {
    CBOR.map(
        [
            0: .unsigned(1), 1: .bytes(otherDevice.bytes),
            3: .unsigned(1_760_000_000_000), 4: .unsigned(0), 5: .array([]),
            7: .bytes(ChangeRandom.random().bytes), 8: .text("test 2"), 9: .unsigned(0),
        ].merging(changes) { $1 }
    ).encoded()
}

func id(_ change: Data) -> ChangeID { LogOperation.decode(change).verdict.id! }
