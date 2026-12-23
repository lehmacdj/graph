import Foundation
import GraphEncryption
import GraphStore
import Testing
@testable import GraphSync

let testGraph = GraphID(uncheckedBytes: Data(repeating: 7, count: 16))

func testKeys(_ graph: GraphID = testGraph) -> GraphKeys {
    GraphKeys(graph: graph, key: GraphKey(bytes: Data(repeating: 1, count: 32))!)
}

func testDevice(_ number: UInt8) -> DeviceID {
    DeviceID(uncheckedBytes: Data(repeating: number, count: 16))
}

func testStatus(
    _ device: UInt8, head: UInt64 = 0, retired: DeviceStatus.Retirement? = nil,
    laterElements: [CBOR] = []
) -> DeviceStatus {
    DeviceStatus(
        graph: testGraph, device: testDevice(device), head: head,
        vector: [testDevice(2): 5, testDevice(1): 3], name: "Mac", program: "test",
        retired: retired, laterElements: laterElements)
}

@Suite struct DeviceRecordTests {
    /// The contents in docs/storage-sync-vectors/encryption.json.
    struct Vectors: Decodable {
        struct Graph: Decodable { let id: String }
        struct Envelope: Decodable {
            struct Content: Decodable { let hex: String? }
            let name, objectName: String
            let content: Content
        }
        let graph: Graph
        let envelopes: [Envelope]

        static func load() throws -> Vectors {
            var url = URL(filePath: #filePath)
            for _ in 0..<5 { url.deleteLastPathComponent() }
            url.append(path: "docs/storage-sync-vectors/encryption.json")
            return try JSONDecoder().decode(Vectors.self, from: Data(contentsOf: url))
        }

        func content(_ name: String) throws -> (name: ObjectName, bytes: Data) {
            let envelope = try #require(envelopes.first { $0.name == name })
            return (
                try #require(ObjectName(path: envelope.objectName)),
                try #require(envelope.content.hex.flatMap(Data.init(hex:))))
        }
    }

    @Test(arguments: ["status", "status-retired"]) func statusVectors(name: String) throws {
        let vectors = try Vectors.load()
        let graph = try #require(GraphID(hex: vectors.graph.id))
        let (object, bytes) = try vectors.content(name)
        guard case .status(let device) = object,
            case .valid(let status) = DeviceStatus.read(bytes, graph: graph, device: device)
        else {
            Issue.record("the status was not read")
            return
        }
        #expect(status.encoded() == bytes)
        #expect((status.retired != nil) == (name == "status-retired"))
        #expect(status.vector[device] == status.head)
    }

    @Test(arguments: ["directory-one-device", "directory-later-element"])
    func directoryVectors(name: String) throws {
        let vectors = try Vectors.load()
        let graph = try #require(GraphID(hex: vectors.graph.id))
        let bytes = try vectors.content(name).bytes
        guard case .valid(let directory) = DeviceDirectory.read(bytes, graph: graph) else {
            Issue.record("the directory was not read")
            return
        }
        #expect(directory.encoded() == bytes)
        #expect(directory.laterElements.count == (name == "directory-one-device" ? 0 : 1))
    }

    @Test func newerVersions() throws {
        let vectors = try Vectors.load()
        let graph = try #require(GraphID(hex: vectors.graph.id))
        let status = try vectors.content("status-newer-version").bytes
        let directory = try vectors.content("directory-newer-version").bytes
        #expect(DeviceStatus.read(status, graph: graph, device: testDevice(1)) == .newerVersion(2))
        #expect(DeviceDirectory.read(directory, graph: graph) == .newerVersion(2))
    }

    /// Replaces one element of a valid status.
    @Test(arguments: [
        (0, CBOR.text("1")), (1, .bytes(Data(repeating: 8, count: 16))),
        (2, .bytes(testDevice(9).bytes)), (3, .integer(-1)), (3, .unsigned(1 << 63)),
        (4, .null), (4, .array([.array([.bytes(testDevice(1).bytes), .unsigned(0)])])),
        (4, .array([.array([.bytes(testDevice(1).bytes), .unsigned(1 << 63)])])),
        (4, .array([
            .array([.bytes(testDevice(2).bytes), .unsigned(1)]),
            .array([.bytes(testDevice(1).bytes), .unsigned(1)]),
        ])),
        (4, .array([
            .array([.bytes(testDevice(1).bytes), .unsigned(1)]),
            .array([.bytes(testDevice(1).bytes), .unsigned(2)]),
        ])),
        (5, .text("a\u{0}b")), (5, .bytes(Data())), (6, .text("\u{0}")),
        (7, .array([.unsigned(1)])),
        (7, .array([.unsigned(1 << 63), .bytes(testDevice(1).bytes)])),
        (7, .array([.unsigned(1), .bytes(Data([1]))])),
    ]) func junkStatuses(element: Int, value: CBOR) throws {
        var items = try #require(CBOR.decode(testStatus(1).encoded()).arrayValue)
        items[element] = value
        guard case .junk = DeviceStatus.read(
            CBOR.array(items).encoded(), graph: testGraph, device: testDevice(1))
        else {
            Issue.record("the status was accepted")
            return
        }
    }

    @Test func malformedRecords() throws {
        let status = testStatus(1).encoded()
        for bytes in [Data(), status.dropLast(), status + [0], Data([0x80]), Data([0x01])] {
            guard case .junk = DeviceStatus.read(
                Data(bytes), graph: testGraph, device: testDevice(1))
            else {
                Issue.record("\(bytes.hexString) was accepted")
                continue
            }
        }
        let unsorted = CBOR.array([
            .unsigned(1), .bytes(testGraph.bytes),
            .array([.bytes(testDevice(2).bytes), .bytes(testDevice(1).bytes)]),
        ])
        guard case .junk = DeviceDirectory.read(unsorted.encoded(), graph: testGraph) else {
            Issue.record("an unsorted directory was accepted")
            return
        }
    }

    @Test func laterElementsSurvive() throws {
        let later: [CBOR] = [.anyMap([.init(key: .text("k"), value: .true)]), .float16(0x3c00)]
        let status = testStatus(1, head: 4, laterElements: later)
        guard case .valid(var read) = DeviceStatus.read(
            status.encoded(), graph: testGraph, device: testDevice(1))
        else {
            Issue.record("the status was not read")
            return
        }
        #expect(read == status)
        read.retired = .init(wall: -5, by: testDevice(2))
        guard case .valid(let again) = DeviceStatus.read(
            read.encoded(), graph: testGraph, device: testDevice(1))
        else {
            Issue.record("the retired status was not read")
            return
        }
        #expect(again.laterElements == later)
        #expect(again.retired == read.retired)
    }
}

@Suite struct RemoteGraphTests {
    let store = InMemoryObjectStore()
    let remote: RemoteGraph

    init() {
        remote = RemoteGraph(
            store: store, prefix: "p", keys: testKeys(),
            retries: RetryPolicy(attempts: 4) { _ in })
    }

    func status(_ device: UInt8) async throws -> RemoteGraph.Version<DeviceStatus>? {
        if case .found(let version) = try await remote.status(of: testDevice(device)) {
            version
        } else {
            nil
        }
    }

    func directory() async throws -> RecordContent<DeviceDirectory>? {
        if case .found(let version) = try await remote.directory() { version.content } else { nil }
    }

    @Test func statuses() async throws {
        #expect(try await remote.status(of: testDevice(1)) == .absent)
        let first = testStatus(1, head: 1)
        guard case .written(let etag) = try await remote.write(first, over: nil) else {
            Issue.record("the create was refused")
            return
        }
        #expect(await store.keys == ["p/\(testGraph.hex)/devices/v1/\(testDevice(1).hex)"])
        #expect(try await status(1)?.content == .valid(first))
        #expect(try await status(1)?.etag == etag)
        #expect(try await remote.status(of: testDevice(1), unless: etag) == .unchanged)
        #expect(try await remote.write(first, over: nil) == .changed)
        let second = testStatus(1, head: 2)
        guard case .written = try await remote.write(second, over: etag) else {
            Issue.record("the replacement was refused")
            return
        }
        #expect(try await remote.write(first, over: etag) == .changed)
        #expect(try await status(1)?.content == .valid(second))
    }

    @Test func junk() async throws {
        let key = remote.key(.status(testDevice(1)))
        let other = try testKeys().seal(testStatus(2).encoded(), as: .status(testDevice(2)))
        for bytes in [Data("nonsense".utf8), other] {
            try await store.put(key, .data(bytes))
            guard case .junk = try await status(1)?.content else {
                Issue.record("junk was accepted")
                continue
            }
        }
    }

    /// One damaged download is no reason to replace an object, or to take a
    /// device for one without a status.
    @Test func damageFromTransit() async throws {
        _ = try await remote.write(testStatus(1), over: nil)
        await store.damageDownloads(of: remote.key(.status(testDevice(1))))
        #expect(try await status(1)?.content == .valid(testStatus(1)))

        let written = DeviceDirectory(
            graph: testGraph, devices: [testDevice(1)], laterElements: [.text("later")])
        _ = try await remote.write(written, over: nil)
        await store.damageDownloads(of: remote.key(.directory))
        try await remote.addToDirectory([testDevice(1)])
        #expect(try await directory() == .valid(written))
    }

    /// A failure before the write, and one after it whose answer is lost.
    @Test func unclearWrites() async throws {
        await store.inject(.init(.put))
        await store.inject(.init(.head))
        guard case .written(let etag) = try await remote.write(testStatus(1), over: nil) else {
            Issue.record("the write was not sent again")
            return
        }
        #expect(await store.requestCounts[.put] == 2)

        await store.inject(.init(.put, afterApplying: true))
        #expect(try await remote.write(testStatus(1, head: 1), over: etag) == .changed)
        #expect(await store.requestCounts[.put] == 3)
        #expect(try await status(1)?.content == .valid(testStatus(1, head: 1)))
    }

    @Test func failuresThatDoNotEnd() async throws {
        for _ in 0..<4 { await store.inject(.init(.put)) }
        await #expect(throws: ObjectStoreError.self) {
            try await remote.write(testStatus(1), over: nil)
        }
        await store.clearFaults()
        // A refusal of the request itself is not tried again.
        let denied = ObjectStoreError.http(
            status: 403, code: "AccessDenied", message: nil, request: "PUT")
        await store.inject(.init(.put, error: denied))
        await #expect(throws: denied) { try await remote.write(testStatus(1), over: nil) }
        #expect(try await status(1) == nil)
    }

    @Test func directoryAdditions() async throws {
        #expect(try await remote.addToDirectory([]) == [])
        #expect(await store.keys == [])
        #expect(try await remote.addToDirectory([testDevice(1)]) == [testDevice(1)])
        let writes = await store.requestCounts[.put]
        #expect(try await remote.addToDirectory([testDevice(1)]) == [testDevice(1)])
        #expect(await store.requestCounts[.put] == writes)
        // Complete it from the statuses.
        _ = try await remote.write(testStatus(3), over: nil)
        #expect(try await remote.addToDirectory([testDevice(2)]).count == 2)
        #expect(try await remote.addToDirectory([], completing: true).count == 3)
    }

    @Test func directoryKeepsLaterElements() async throws {
        let written = DeviceDirectory(
            graph: testGraph, devices: [testDevice(1)], laterElements: [.text("later")])
        _ = try await remote.write(written, over: nil)
        try await remote.addToDirectory([testDevice(2)])
        #expect(try await directory() == .valid(DeviceDirectory(
            graph: testGraph, devices: [testDevice(1), testDevice(2)],
            laterElements: [.text("later")])))
    }

    @Test func missingAndDamagedDirectories() async throws {
        _ = try await remote.write(testStatus(1), over: nil)
        #expect(try await remote.addToDirectory([testDevice(2)])
            == [testDevice(1), testDevice(2)])
        try await store.put(remote.key(.directory), .data(Data("nonsense".utf8)))
        #expect(try await remote.addToDirectory([]) == [testDevice(1)])
        guard case .valid = try await directory() else {
            Issue.record("the directory was not repaired")
            return
        }
    }

    @Test func directoryOfANewerVersionIsLeftAlone() async throws {
        let content = CBOR.array([.unsigned(2), .text("another layout")]).encoded()
        let bytes = try testKeys().seal(content, as: .directory)
        try await store.put(remote.key(.directory), .data(bytes))
        await #expect(throws: NewerRemoteFormat.directory(2)) {
            try await remote.addToDirectory([testDevice(1)])
        }
        #expect(await store.object(remote.key(.directory)) == bytes)
    }

    @Test func simultaneousDirectoryAdditions() async throws {
        for _ in 0..<3 { await store.inject(.init(.put, afterApplying: true)) }
        try await withThrowingTaskGroup(of: Void.self) { group in
            for number in 1...10 {
                group.addTask {
                    try await remote.addToDirectory([testDevice(UInt8(number))])
                }
            }
            try await group.waitForAll()
        }
        #expect(try await directory() == .valid(DeviceDirectory(
            graph: testGraph, devices: Set((1...10).map { testDevice(UInt8($0)) }))))
    }
}
