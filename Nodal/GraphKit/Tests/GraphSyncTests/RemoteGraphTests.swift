import Foundation
import GraphStore
import Testing
import VectorBytes
@testable import GraphEncryption
@testable import GraphSync

let testGraph = GraphID(uncheckedBytes: Data(repeating: 7, count: 16))

func testKeys(_ graph: GraphID = testGraph) -> GraphKeys {
    GraphKeys(graph: graph, key: GraphKey(bytes: Data(repeating: 1, count: 32))!)
}

func testDevice(_ number: UInt8) -> DeviceID {
    DeviceID(uncheckedBytes: Data(repeating: number, count: 16))
}

func testStatus(
    _ device: UInt8, count: UInt64 = 0, retired: DeviceStatus.Retirement? = nil,
    laterElements: [CBOR] = []
) -> DeviceStatus {
    DeviceStatus(
        graph: testGraph, device: testDevice(device), count: count,
        lastIDs: [ChangeID(uncheckedBytes: Data(repeating: 3, count: 16))], name: "Mac", program: "test",
        retired: retired, laterElements: laterElements)
}

@Suite(.removingGraphs) struct DeviceRecordTests {
    /// The contents in docs/storage-sync-vectors/encryption.json.
    struct Vectors: Decodable {
        struct Graph: Decodable {
            let id, key: String

            var keys: GraphKeys {
                GraphKeys(graph: GraphID(hex: id)!, key: GraphKey(bytes: Data(hex: key)!)!)
            }
        }
        /// One of `envelopes` or `refused`.
        struct Object: Decodable, CustomTestStringConvertible {
            struct Piece: Decodable {
                let hex: String?
                let sealed: VectorEnvelope?
            }
            let name, objectName: String
            /// Of an object that is refused.
            let outcome: String?
            let pieces: [Piece]?
            let salt: String?
            let content: VectorContent?

            var testDescription: String { name }
            var isRecord: Bool { objectName.hasPrefix("devices/") }

            func bytes() throws -> Data {
                let keys = Vectors.shared.graph.keys
                if let content, let salt {
                    return try keys.seal(
                        content.bytes(), as: #require(ObjectName(path: objectName)),
                        salt: #require(Data(hex: salt)))
                }
                return try #require(pieces).reduce(into: Data()) { bytes, piece in
                    if let sealed = piece.sealed {
                        bytes += try sealed.bytes(keys: keys)
                    } else {
                        bytes += try #require(piece.hex.flatMap { Data(hex: $0) })
                    }
                }
            }
        }
        struct Status: Decodable, CustomTestStringConvertible {
            struct Content: Decodable {
                struct Retirement: Decodable {
                    let wall: Int64
                    let by: DeviceID

                    init(from decoder: any Decoder) throws {
                        var pair = try decoder.unkeyedContainer()
                        wall = try pair.decode(Int64.self)
                        by = DeviceID(hex: try pair.decode(String.self))!
                    }
                }
                let device, name, program: String
                let count: UInt64
                let lastIds: [String]?
                /// They are the numbers below this one.
                let lastIdsBelow: UInt64?
                let later: [String]
                let retired: Retirement?

                var ids: Set<ChangeID> {
                    if let lastIds { return Set(lastIds.map { ChangeID(hex: $0)! }) }
                    return Set((0..<lastIdsBelow!).map { number in
                        let end = withUnsafeBytes(of: number.bigEndian) { Data($0) }
                        return ChangeID(bytes: Data(count: 8) + end)!
                    })
                }
            }
            let name, outcome, device: String
            let cbor: String?
            let pieces: [VectorPiece]?
            let length: Int?
            let sha256: String?
            let status: Content?

            var testDescription: String { name }

            func bytes() throws -> Data {
                try vectorBytes(hex: cbor, pieces: pieces, length: length, sha256: sha256)
            }
        }
        struct Directory: Decodable, CustomTestStringConvertible {
            struct Content: Decodable { let devices, later: [String] }
            let name, outcome, cbor: String
            let directory: Content?

            var testDescription: String { name }
        }
        let graph: Graph
        let otherGraphs: [Graph]
        let envelopes, refused: [Object]
        let statuses: [Status]
        let directories: [Directory]

        static let shared: Vectors = {
            var url = URL(filePath: #filePath)
            for _ in 0..<5 { url.deleteLastPathComponent() }
            url.append(path: "docs/storage-sync-vectors/encryption.json")
            return try! JSONDecoder().decode(Vectors.self, from: Data(contentsOf: url))
        }()
    }

    let vectorGraph = GraphID(hex: Vectors.shared.graph.id)!

    @Test(arguments: Vectors.shared.statuses) func statusVectors(_ vector: Vectors.Status) throws {
        let bytes = try vector.bytes()
        let device = try #require(DeviceID(hex: vector.device))
        switch (vector.outcome, DeviceStatus.read(bytes, graph: vectorGraph, device: device)) {
        case ("valid", .valid(let status)):
            let content = try #require(vector.status)
            #expect(status == DeviceStatus(
                graph: vectorGraph, device: try #require(DeviceID(hex: content.device)),
                count: content.count, lastIDs: content.ids,
                name: content.name, program: content.program,
                retired: content.retired.map { .init(wall: $0.wall, by: $0.by) },
                laterElements: try content.later.map { try CBOR.decode(Data(hex: $0)!) }))
            #expect(status.encoded() == bytes)
        case ("newer-version", .newerVersion), ("invalid", .junk): break
        case (_, let result): Issue.record("expected \(vector.outcome), got \(result)")
        }
    }

    @Test(arguments: Vectors.shared.directories)
    func directoryVectors(_ vector: Vectors.Directory) throws {
        let bytes = try #require(Data(hex: vector.cbor))
        switch (vector.outcome, DeviceDirectory.read(bytes, graph: vectorGraph)) {
        case ("valid", .valid(let directory)):
            let content = try #require(vector.directory)
            #expect(directory == DeviceDirectory(
                graph: vectorGraph, devices: Set(content.devices.map { DeviceID(hex: $0)! }),
                laterElements: try content.later.map { try CBOR.decode(Data(hex: $0)!) }))
            #expect(directory.encoded() == bytes)
        case ("newer-version", .newerVersion), ("invalid", .junk): break
        case (_, let result): Issue.record("expected \(vector.outcome), got \(result)")
        }
    }

    /// Every status and directory among the envelopes, as they are in a bucket. A
    /// reader of the bucket has rules of its own: a longest object, and what
    /// another key means.
    @Test(arguments: (Vectors.shared.envelopes + Vectors.shared.refused).filter(\.isRecord))
    func recordsInABucket(_ vector: Vectors.Object) async throws {
        let bucket = InMemoryObjectStore()
        let keys = Vectors.shared.graph.keys
        let remote = RemoteGraph(
            store: bucket, prefix: "p", keys: keys, retries: RetryPolicy(attempts: 2) { _ in })
        let name = try #require(ObjectName(path: vector.objectName))
        try await bucket.put(remote.key(name), .data(vector.bytes()))

        func check<Record>(
            _ read: () async throws -> RemoteGraph.RecordReading<Record>,
            _ parse: (Data) -> RecordContent<Record>
        ) async throws {
            if vector.outcome == "another-key" {
                let error = WrongGraphKey(
                    object: remote.key(name), found: Vectors.shared.otherGraphs[0].keys.id,
                    expected: keys.id)
                await #expect(throws: error) { _ = try await read() }
                return
            }
            guard case .found(let version) = try await read() else {
                Issue.record("the object wasn't found")
                return
            }
            if let content = vector.content {
                #expect(vector.outcome == nil)
                #expect(version.content == parse(try content.bytes()))
            }
            let isJunk = if case .junk = version.content { true } else { false }
            #expect(isJunk == (vector.outcome == "junk"))
        }
        if case .status(let device) = name {
            try await check({ try await remote.status(of: device) }) {
                DeviceStatus.read($0, graph: vectorGraph, device: device)
            }
        } else {
            try await check({ try await remote.directory() }) {
                DeviceDirectory.read($0, graph: vectorGraph)
            }
        }
    }

    /// Replaces one element of a valid status.
    @Test(arguments: [
        (0, CBOR.text("1")), (1, .bytes(Data(repeating: 8, count: 16))),
        (2, .bytes(testDevice(9).bytes)), (3, .integer(-1)), (3, .unsigned(1 << 63)),
        (4, .null), (4, .array([.bytes(Data([1]))])),
        (4, .array([.bytes(testDevice(2).bytes), .bytes(testDevice(1).bytes)])),
        (4, .array([.bytes(testDevice(1).bytes), .bytes(testDevice(1).bytes)])),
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
        let status = testStatus(1, count: 4, laterElements: later)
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

@Suite(.removingGraphs) struct DeviceNameTests {
    @Test func names() {
        for (name, written) in [
            ("Mac", "Mac"), ("", ""), ("a\0b\0", "ab"),
            (String(repeating: "a", count: 300), String(repeating: "a", count: 255)),
            (String(repeating: "é", count: 200), String(repeating: "é", count: 127)),
            // One character of several scalars isn't divided.
            (String(repeating: "a", count: 250) + "👩‍💻", String(repeating: "a", count: 250)),
        ] {
            #expect(DeviceStatus.name(from: name) == written)
        }
    }

    /// The status has the shorter name, and isn't written again for that.
    @Test func inTheStatus() async throws {
        let bucket = InMemoryObjectStore(), clock = TimeBox()
        let device = try await TestDevice(bucket, clock) {
            $0.deviceName = { "a\0" + String(repeating: "b", count: 300) }
        }
        #expect(try await device.engine.completeCycle().error == nil)
        let puts = await bucket.requestCounts[.put]
        let id = try await device.store.deviceID()
        let row = try await device.store.devices().first { $0.device == id }
        #expect(row?.name == "a" + String(repeating: "b", count: 254))
        for _ in 0..<2 {
            clock.advance(by: .seconds(60))
            #expect(try await device.engine.completeCycle().error == nil)
        }
        #expect(await bucket.requestCounts[.put] == puts)
    }
}

@Suite(.removingGraphs) struct RemoteGraphTests {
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
        let first = testStatus(1, count: 1)
        guard case .written(let etag) = try await remote.write(first, over: nil) else {
            Issue.record("the create was refused")
            return
        }
        #expect(await store.keys == ["p/\(testGraph.hex)/devices/v1/\(testDevice(1).hex)"])
        #expect(try await status(1)?.content == .valid(first))
        #expect(try await status(1)?.etag == etag)
        #expect(try await remote.status(of: testDevice(1), unless: etag) == .unchanged)
        #expect(try await remote.write(first, over: nil) == .changed)
        let second = testStatus(1, count: 2)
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

    /// Junk that isn't even fetched, whatever it holds.
    @Test func tooLongRecords() async throws {
        let ids = (0..<70_000).map { DeviceID(uncheckedBytes: Data(count: 13) + [
            UInt8($0 >> 16), UInt8($0 >> 8 & 0xff), UInt8($0 & 0xff)]) }
        for (count, isJunk) in [(50_000, false), (70_000, true)] {
            let directory = DeviceDirectory(graph: testGraph, devices: Set(ids[..<count]))
            try await store.put(
                remote.key(.directory),
                .data(testKeys().seal(directory.encoded(), as: .directory)))
            guard case .junk(let reason) = try await self.directory() else {
                #expect(!isJunk)
                continue
            }
            #expect(isJunk)
            #expect(reason.contains("1 MiB"))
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
        #expect(try await remote.write(testStatus(1, count: 1), over: etag) == .changed)
        #expect(await store.requestCounts[.put] == 3)
        #expect(try await status(1)?.content == .valid(testStatus(1, count: 1)))
    }

    /// A service that is overloaded gets no second request at once.
    @Test func pausesBeforeEveryRepetition() async throws {
        for request in [.put, .head, .put] as [InMemoryObjectStore.Request] {
            await store.inject(.init(request))
        }
        let pauses = Shared<[[Int]]>([])
        let remote = RemoteGraph(
            store: store, prefix: "", keys: testKeys(),
            retries: RetryPolicy(attempts: 4) { [store] number in
                let puts = await store.requestCounts[.put] ?? 0
                pauses.change { $0.append([number, puts]) }
            })
        guard case .written = try await remote.write(testStatus(1), over: nil) else {
            Issue.record("the write was not sent again")
            return
        }
        #expect(pauses.value == [[1, 1], [2, 1], [3, 2]])
        #expect(await store.requestCounts[.put] == 3)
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

    /// The first try can still arrive, so a refusal of the second one doesn't say that nothing was
    /// written. A user would be told that a device isn't retired, and it is.
    @Test func refusalAfterAnUnclearWrite() async throws {
        let denied = ObjectStoreError.http(
            status: 403, code: "AccessDenied", message: nil, request: "PUT")
        await store.inject(.init(.put))
        await store.inject(.init(.put, error: denied))
        let error = await #expect(throws: ObjectStoreError.self) {
            try await remote.write(testStatus(1), over: nil)
        }
        #expect(error?.mayHaveWritten == true)
        #expect(await store.requestCounts[.put] == 2)
    }

    @Test func directoryAdditions() async throws {
        #expect(try await remote.addToDirectory([]) == [])
        #expect(await store.keys == [])
        #expect(try await remote.addToDirectory([testDevice(1)]) == [testDevice(1)])
        let writes = await store.requestCounts[.put]
        #expect(try await remote.addToDirectory([testDevice(1)]) == [testDevice(1)])
        #expect(await store.requestCounts[.put] == writes)
        #expect(try await remote.addToDirectory([testDevice(2)]).count == 2)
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
        // What a later version added is lost with it.
        _ = try await store.delete(remote.key(.directory))
        _ = try await remote.write(
            DeviceDirectory(
                graph: testGraph, devices: [testDevice(1)], laterElements: [.text("later")]),
            over: nil)
        try await store.put(remote.key(.directory), .data(Data("nonsense".utf8)))
        #expect(try await remote.addToDirectory([]) == [testDevice(1)])
        #expect(try await directory()
            == .valid(DeviceDirectory(graph: testGraph, devices: [testDevice(1)])))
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

    /// It shows that something went wrong, so it stays. A status with another
    /// key is only junk.
    @Test func directoryOfAnotherKeyIsLeftAlone() async throws {
        let other = GraphKeys(graph: testGraph, key: try .random())
        let key = remote.key(.directory)
        let directory = DeviceDirectory(graph: testGraph, devices: [testDevice(1)]).encoded()
        let bytes = try other.seal(directory, as: .directory)
        try await store.put(key, .data(bytes))
        let error = WrongGraphKey(object: key, found: other.id, expected: testKeys().id)
        await #expect(throws: error) { try await remote.directory() }
        await #expect(throws: error) { try await remote.addToDirectory([testDevice(1)]) }
        #expect(await store.object(key) == bytes)
        let text = """
            The list of the graph's devices in the bucket was encrypted with the key \(other.id.hex), \
            but this device has the key \(testKeys().id.hex) for the graph, so it doesn't sync. If you \
            have the other key, you can merge into the graph that is there, with ge sync join --merge. \
            Otherwise, if no other device syncs with this bucket and you need nothing that is in it, \
            delete the object \(key) (wrong-graph-key)
            """
        #expect("\(error)" == text)

        let status = try other.seal(testStatus(1).encoded(), as: .status(testDevice(1)))
        try await store.put(remote.key(.status(testDevice(1))), .data(status))
        guard case .junk = try await self.status(1)?.content else {
            Issue.record("a status with another key was accepted")
            return
        }

        // Read once more before that is believed.
        let front = HookedStore(store)
        front.after { [store] request, _ in
            guard request == .get else { return }
            try await store.put(key, .data(testKeys().seal(directory, as: .directory)))
        }
        let remote = RemoteGraph(
            store: front, prefix: "p", keys: testKeys(),
            retries: RetryPolicy(attempts: 2) { _ in })
        #expect(try await remote.addToDirectory([testDevice(1)]) == [testDevice(1)])
        #expect(front.gets[key] == 2)
    }

    /// A bucket that refuses every write, as if others were faster each time.
    @Test func directoryThatKeepsChanging() async throws {
        let front = HookedStore(store)
        let key = remote.key(.directory)
        let writes = Shared(0), pauses = Shared<[Int]>([])
        front.before { [store] request, _ in
            guard request == .put else { return }
            writes.change { $0 += 1 }
            if writes.value > 100 { throw Stopped() }
            try await store.put(key, .data(testKeys().seal(
                DeviceDirectory(graph: testGraph, devices: []).encoded(), as: .directory)))
        }
        let remote = RemoteGraph(
            store: front, prefix: "p", keys: testKeys(),
            retries: RetryPolicy(attempts: 4) { attempt in pauses.change { $0.append(attempt) } })
        await #expect(throws: DirectoryHasChanged.self) {
            try await remote.addToDirectory([testDevice(1)])
        }
        #expect(writes.value == 4)
        #expect(pauses.value == [1, 2, 3])
    }

    @Test func simultaneousDirectoryAdditions() async throws {
        for _ in 0..<3 { await store.inject(.init(.put, afterApplying: true)) }
        let remote = RemoteGraph(
            store: store, prefix: "p", keys: testKeys(),
            retries: RetryPolicy(attempts: 20) { _ in })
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
