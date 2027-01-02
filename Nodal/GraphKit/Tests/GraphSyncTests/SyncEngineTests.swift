import Foundation
import GraphEncryption
import GraphLog
import GraphStore
import Synchronization
import Testing
@testable import GraphLogStore
@testable import GraphSync

struct Stopped: Error {}

let testRemote = SyncRemote(endpoint: "https://storage.example", bucket: "test", prefix: "")

/// A database with an engine, on a clock that several share.
struct TestDevice {
    let store: LogStore
    let engine: SyncEngine
    let cache: URL
    /// Counts the transactions, and can stop the program after one.
    let didCommit: Shared<@Sendable () throws -> Void>

    /// - Parameter directory: an existing graph, or nil for a new one.
    /// - Parameter graph: what the configuration names. By default the one that is there.
    /// - Parameter remote: what the configuration calls the bucket.
    init(
        _ bucket: any ObjectStore, _ clock: TimeBox, at directory: URL? = nil,
        graph: GraphID? = nil, remote: SyncRemote = testRemote,
        keys: any GraphKeyStore = InMemoryGraphKeyStore(testKeys()), fetches: Int = 1,
        change: (inout EngineOptions) -> Void = { _ in },
        ofStore changeStore: (inout LogStore.Options) -> Void = { _ in }
    ) async throws {
        cache = temporaryGraphDirectory("cache")
        try FileManager.default.createDirectory(at: cache, withIntermediateDirectories: true)
        let hook = Shared<@Sendable () throws -> Void>({})
        didCommit = hook
        var options = LogStore.Options.test(now: { clock.wall })
        options.didCommit = { try hook.value() }
        changeStore(&options)
        store = try directory.map { try LogStore(at: $0, options: options) }
            ?? LogStore.create(
                at: temporaryGraphDirectory(), mode: .synced, graph: testGraph, remote: remote,
                options: options)
        var engineOptions = testOptions(clock, cache: cache, fetches: fetches)
        change(&engineOptions)
        let there = try await store.graphID()
        let named = graph ?? there
        engine = SyncEngine(
            store: store, lock: try #require(await EngineLock.tryAcquire(graph: store.directory)),
            bucket: bucket, graph: named, remote: remote, keys: keys, options: engineOptions)
    }

    /// A copy of the database as it is now.
    func copy() throws -> URL {
        let copy = temporaryGraphDirectory("copy")
        try FileManager.default.createDirectory(
            at: copy.deletingLastPathComponent(), withIntermediateDirectories: true)
        try FileManager.default.copyItem(at: store.directory, to: copy)
        return copy
    }

    func addNode() async throws { try await store.write { _ = try $0.createNode() } }
}

extension LogStore {
    /// Everything that the tables of the graph hold, with changes by their ids.
    func contents() throws -> [String] {
        try [
            "SELECT 'edge', hex(id), idx, s, l, o FROM edge JOIN change ON change = n",
            "SELECT 'node', hex(id), idx, node.n FROM node JOIN change ON change = change.n",
            """
            SELECT 'data', hex(id), idx, data.n, hex(hash), size, hex(inline)
            FROM data JOIN change ON change = change.n
            """,
            "SELECT 'time', * FROM node_time",
            "SELECT 'change', hex(id), state FROM change WHERE state <> 0",
        ].flatMap { sql in
            try db.rows(sql).map { $0.values.map { "\($0)" }.joined(separator: " ") }
        }.sorted()
    }

    func changeIDs() throws -> Set<Data> {
        Set(try db.rows("SELECT id FROM change WHERE state <> 0").map { $0.blob(0) })
    }

    /// Those that others name and this lacks.
    func missingIDs() throws -> Set<Data> {
        Set(try db.rows("SELECT id FROM change WHERE state = 0").map { $0.blob(0) })
    }

    func unsentIDs() throws -> Set<Data> {
        Set(try db.rows("SELECT id FROM change WHERE not_sent = 1").map { $0.blob(0) })
    }

    /// As an engine does whose news doesn't come.
    fileprivate func markSentSilently() throws {
        try db.execute("UPDATE change SET not_sent = 0")
    }
}

@Suite(.removingGraphs) struct SyncEngineTests {
    let bucket = InMemoryObjectStore(pageSize: 3)
    let front: HookedStore
    let clock = TimeBox()

    init() { front = HookedStore(bucket) }

    var directory: String { "\(testGraph.hex)/devices/v1/directory" }

    @Test func syncsTwoDevices() async throws {
        let a = try await TestDevice(front, clock), b = try await TestDevice(front, clock)
        let blob = try a.store.content(Data(repeating: 1, count: 3_000))
        try await a.store.write { try $0.setData(blob, of: try $0.createNode()) }
        try await b.addNode()
        for device in [a, b, a] {
            let cycle = try await device.engine.completeCycle()
            #expect(cycle.error == nil)
            #expect(cycle.state == .syncing)
        }
        #expect(try await a.store.contents() == b.store.contents())
        #expect(try await a.store.unsentChanges().count == 0)
        #expect(try await a.store.notices() == [])
        try await b.store.want(blob.hash!)
        #expect(try await b.engine.serveWants() == nil)
        #expect(b.store.blobs.contains(blob.hash!))
    }

    // MARK: The key

    /// With a wrong key, everything good in the bucket looks like junk.
    @Test func neverUsesAWrongKey() async throws {
        let first = try await TestDevice(front, clock)
        try await first.addNode()
        #expect(await first.engine.cycle(.now).sent == 1)
        let objects = await bucket.objects()
        let right = testKeys()
        let other = GraphKeys(graph: testGraph, key: try .random())
        let wrongBytes = InMemoryGraphKeyStore()
        await wrongBytes.set(other.key.bytes, graph: testGraph, id: right.id)
        for (keys, isRecorded, code) in [
            (InMemoryGraphKeyStore(other), false, "key-needed"),
            // The recorded key is needed, whatever else there is.
            (InMemoryGraphKeyStore(other), true, "key-needed"),
            (wrongBytes, false, "invalid-key-item"),
            (wrongBytes, true, "invalid-key-item"),
        ] {
            let device = try await TestDevice(front, clock, keys: keys)
            if isRecorded { try await device.store.recordKey(right.id) }
            try await device.addNode()
            let file = ContentHash(of: Data("elsewhere".utf8))
            try await device.store.want(file)
            for occasion in [SyncEngine.Occasion.now, .flush, .due] {
                let cycle = await device.engine.cycle(occasion)
                #expect(cycle.state == .lacksKey)
                #expect(cycle.error?.contains(code) == true)
                #expect(!cycle.hasDiscovered)
                clock.advance(by: .seconds(300))
            }
            // Whoever waits for a file hears of it.
            #expect(try await device.engine.serveWants() == nil)
            #expect(try await device.store.want(for: file)?.error?.contains(code) == true)
            #expect(await bucket.objects() == objects)
            #expect(try await device.store.unsentChanges().count == 1)
            #expect(try await device.store.syncState().key == (isRecorded ? right.id : nil))
            #expect(try await device.store.notices().contains { $0.hasPrefix("key needed") }
                == (code == "key-needed"))
        }

        // So does one who waits while the bucket can't be reached to find the key.
        let offline = try await TestDevice(front, clock)
        let file = ContentHash(of: Data("elsewhere".utf8))
        try await offline.store.want(file)
        front.before { request, _ in throw InMemoryObjectStore.Fault(request).error }
        #expect(await offline.engine.cycle(.now).error != nil)
        #expect(try await offline.engine.serveWants() == nil)
        #expect(try await offline.store.want(for: file)?.error != nil)
        front.before(nil)

        // Among several, the one that opens the directory is the right one.
        let device = try await TestDevice(
            front, clock, keys: InMemoryGraphKeyStore(other, right))
        #expect(await device.engine.cycle(.now).error == nil)
        #expect(try await device.store.syncState().key == right.id)
        #expect(try await device.store.nodes() == first.store.nodes())
    }

    /// While the directory is sealed with another key, nothing is sent or
    /// replaced, whatever makes the engine run. Afterwards it goes on by itself.
    @Test(arguments: [false, true]) func directoryOfAnotherKey(isNewEngine: Bool) async throws {
        let first = try await TestDevice(front, clock)
        let blob = try first.store.content(Data(repeating: 1, count: 3_000))
        try await first.store.write { try $0.setData(blob, of: try $0.createNode()) }
        #expect(try await first.engine.completeCycle().sent == 1)
        // One engine has read the directory before, the other hasn't.
        let device = try await TestDevice(front, clock)
        if isNewEngine {
            try await device.store.recordKey(testKeys().id)
        } else {
            #expect(await device.engine.cycle(.now).error == nil)
        }
        let good = try #require(await bucket.object(directory))
        let other = GraphKeys(graph: testGraph, key: try .random())
        let bad = try other.seal(
            DeviceDirectory(graph: testGraph, devices: []).encoded(), as: .directory)
        try await bucket.put(directory, .data(bad))
        let objects = await bucket.objects()

        try await device.addNode()
        try await device.store.want(blob.hash!)
        let occasions: [SyncEngine.Occasion] = isNewEngine
            ? [.flush, .due, .now] : [.now, .due, .flush, .due]
        for occasion in occasions {
            let cycle = await device.engine.cycle(occasion)
            let error = try #require(cycle.error)
            for part in [other.id.hex, testKeys().id.hex, "wrong-graph-key"] {
                #expect(error.contains(part))
            }
            #expect(try await device.store.syncText("last_error") == error)
            #expect(cycle.sent == 0)
            #expect(!cycle.hasDiscovered)
            // It has nothing to do until it looks at the directory again.
            clock.advance(by: .seconds(4))
            if occasion != .flush { #expect(try #require(cycle.next) > clock.now) }
            _ = try await device.engine.serveWants()
        }
        #expect(await bucket.objects() == objects)
        #expect(try await device.store.unsentChanges().count == 1)
        #expect(!device.store.blobs.contains(blob.hash!))

        try await bucket.put(directory, .data(good))
        clock.advance(by: .seconds(300))
        let cycle = await device.engine.cycle()
        #expect(cycle.error == nil)
        #expect(cycle.sent == 1)
        #expect(try await device.store.syncText("last_error") == nil)
        _ = try await device.engine.serveWants()
        #expect(device.store.blobs.contains(blob.hash!))
    }

    /// The directory is missing or damaged, and other objects say which key is
    /// the right one.
    @Test(arguments: ["devices/", "ops/", "blobs/"]) func keyFromAnyObject(kind: String) async throws {
        let first = try await TestDevice(front, clock)
        let blob = try first.store.content(Data(repeating: 1, count: 3_000))
        try await first.store.write { try $0.setData(blob, of: try $0.createNode()) }
        _ = try await first.engine.completeCycle()
        for key in await bucket.keys where !key.contains("/\(kind)") || key == directory {
            try await bucket.delete(key)
        }
        try await bucket.put(directory, .data(Data(repeating: 1, count: 200)))
        let keys = InMemoryGraphKeyStore(testKeys(), GraphKeys(graph: testGraph, key: try .random()))
        let device = try await TestDevice(front, clock, keys: keys)
        #expect(await device.engine.cycle(.now).error == nil)
        #expect(try await device.store.syncState().key == testKeys().id)
    }

    /// Anybody who can write to the bucket can name a key in a header, so only an object that
    /// opens says which key is the right one.
    @Test func keyThatADamagedObjectNames() async throws {
        let first = try await TestDevice(front, clock)
        try await first.addNode()
        #expect(try await first.engine.completeCycle().error == nil)
        let other = GraphKeys(graph: testGraph, key: try .random())
        // It is the first one that is tried.
        let name = ObjectName.status(testDevice(0))
        var damaged = try other.seal(testStatus(0).encoded(), as: name)
        damaged[damaged.count - 1] ^= 1
        try await bucket.put("\(testGraph.hex)/\(name.path)", .data(damaged))
        try await bucket.put(directory, .data(Data("nonsense".utf8)))
        let device = try await TestDevice(
            front, clock, keys: InMemoryGraphKeyStore(testKeys(), other))
        _ = await device.engine.cycle(.now)
        #expect(try await device.store.syncState().key == testKeys().id)
    }

    /// Many damaged objects come before the good ones.
    @Test func keyBehindDamagedObjects() async throws {
        let first = try await TestDevice(front, clock)
        try await first.addNode()
        _ = await first.engine.cycle(.now)
        for key in await bucket.keys where !key.contains("/ops/") {
            try await bucket.put(key, .data(Data("nonsense".utf8)))
        }
        for number in UInt8(0)..<10 {
            let name = ObjectName.segment(
                device: DeviceID(uncheckedBytes: Data(count: 15) + [number]), positions: 1...1,
                tag: TagPrefix(uncheckedBytes: Data(count: 16)))
            try await bucket.put("\(testGraph.hex)/\(name.path)", .data(Data("nonsense".utf8)))
        }
        let device = try await TestDevice(front, clock)
        var cycles = 0
        while try await device.store.syncState().key == nil, cycles < 10 {
            let before = await bucket.requestCounts[.get] ?? 0
            _ = await device.engine.cycle(.flush)
            cycles += 1
            if try await device.store.syncState().key == nil {
                // Each attempt has a bound: the directory and four objects twice.
                #expect(await bucket.requestCounts[.get]! - before <= 2 * (1 + 3 * 4))
            }
        }
        #expect((2...4).contains(cycles))
    }

    /// Another device writes the graph's first objects while this one looks for
    /// the key.
    @Test func keyWhileTheFirstObjectsAreWritten() async throws {
        for step in 0..<6 {
            let test = SyncEngineTests()
            let other = try await TestDevice(test.bucket, test.clock)
            try await other.addNode()
            let device = try await TestDevice(test.front, test.clock)
            let requests = Shared(0)
            test.front.before { _, _ in
                if requests.change({ $0 += 1; return $0 }) == step + 1 {
                    _ = await other.engine.cycle(.now)
                }
            }
            #expect(await device.engine.cycle(.now).error == nil)
        }
    }

    @Test func keyOfAnEmptyPlace() async throws {
        let other = GraphKeys(graph: testGraph, key: try .random())
        let several = try await TestDevice(
            front, clock, keys: InMemoryGraphKeyStore(testKeys(), other))
        #expect(await several.engine.cycle(.now).error?.contains("ambiguous-graph-key") == true)
        #expect(await bucket.keys == [])
        let none = try await TestDevice(front, clock, keys: InMemoryGraphKeyStore())
        #expect(await none.engine.cycle(.now).error?.contains("key-needed") == true)
        // There is something, but nothing that can be opened.
        try await bucket.put(directory, .data(Data("nonsense".utf8)))
        let one = try await TestDevice(front, clock)
        #expect(await one.engine.cycle(.now).error?.contains("no-usable-object") == true)
        #expect(await bucket.object(directory) == Data("nonsense".utf8))
        try await bucket.delete(directory)
        #expect(await one.engine.cycle(.now).error == nil)
        #expect(await bucket.object(directory) != nil)
        #expect(try await one.store.syncState().key == testKeys().id)
    }

    /// If the directory is damaged, the other objects still tell which key is missing, so the user
    /// learns that it has to arrive, and isn't told that the bucket is damaged.
    @Test func lacksTheKeyAndTheDirectoryIsDamaged() async throws {
        let first = try await TestDevice(bucket, clock)
        try await first.addNode()
        #expect(try await first.engine.completeCycle().error == nil)
        let damaged = Data("nonsense".utf8)
        try await bucket.put(directory, .data(damaged))
        let keys = InMemoryGraphKeyStore()
        let device = try await TestDevice(front, clock, keys: keys)
        #expect(await device.engine.cycle(.now).error?.contains("key-needed") == true)
        #expect(try await device.store.notices().contains { $0.hasPrefix("key needed") })
        #expect(await bucket.object(directory) == damaged)

        await keys.add(testKeys())
        #expect(await device.engine.cycle(.now).error == nil)
        #expect(try await device.store.nodes() == first.store.nodes())
    }

    /// A repair that used another key would fill the bucket with what no other device can open.
    @Test func repairWaitsForTheKey() async throws {
        let first = try await TestDevice(front, clock)
        try await first.addNode()
        #expect(try await first.engine.completeCycle().error == nil)
        for key in await bucket.keys { try await bucket.delete(key) }
        let keys = InMemoryGraphKeyStore(GraphKeys(graph: testGraph, key: try .random()))
        let device = try await TestDevice(front, clock, at: try first.copy(), keys: keys)
        try await device.store.requestRepair()
        for occasion in [SyncEngine.Occasion.now, .flush, .due] {
            let cycle = await device.engine.cycle(occasion)
            #expect(cycle.state == .lacksKey)
            #expect(cycle.error?.contains("key-needed") == true)
            clock.advance(by: .seconds(300))
        }
        #expect(await bucket.keys == [])
        #expect(try await device.store.syncState().repair != nil)

        await keys.add(testKeys())
        #expect(try await device.engine.completeCycle().error == nil)
        #expect(try await device.store.syncState().repair == nil)
        let objects = await bucket.objects()
        #expect(objects.keys.contains { $0.contains("/ops/v1/") })
        for (key, data) in objects {
            let path = String(key.dropFirst(testGraph.hex.count + 1))
            let name = try #require(ObjectName(path: path))
            #expect(throws: Never.self, "\(key)") { try testKeys().open(data, as: name) }
        }
    }

    /// A newer program has changed the list of devices. What this one sent would be in a log
    /// that nobody looks for.
    @Test func newDeviceBesideANewerDirectory() async throws {
        let device = try await TestDevice(front, clock)
        try await device.store.recordKey(testKeys().id)
        try await device.addNode()
        try await bucket.put(
            directory, .data(testKeys().seal(Data([0x82, 0x02, 0xff]), as: .directory)))
        for _ in 0..<2 {
            #expect(await device.engine.cycle(.now).error?.contains("(upgrade-needed)") == true)
        }
        #expect(await bucket.keys == [directory])
        #expect(try await device.store.unsentChanges().count == 1)
    }

    /// The Keychain is read again when a discovery falls due.
    @Test func keyThatArrivesLater() async throws {
        let keys = InMemoryGraphKeyStore()
        let device = try await TestDevice(front, clock, keys: keys)
        try await device.addNode()
        var cycle = await device.engine.cycle(.now)
        #expect(cycle.next == clock.now + .seconds(30))
        await keys.set(testKeys().key.bytes, graph: testGraph, id: testKeys().id)
        clock.advance(by: .seconds(29))
        #expect(await device.engine.cycle().state == .lacksKey)
        clock.advance(by: .seconds(1))
        cycle = await device.engine.cycle()
        #expect(cycle.state == .syncing)
        #expect(cycle.error == nil)
        #expect(try await device.store.notices() == [])
    }

    /// A look for the key before its time, such as after a changed configuration, doesn't put
    /// off the next one. An edit causes none.
    @Test(arguments: [SyncEngine.Occasion.now, .flush, .due])
    func earlyLooksForTheKey(_ occasion: SyncEngine.Occasion) async throws {
        let keys = CountingKeyStore()
        let device = try await TestDevice(front, clock, keys: keys)
        let start = clock.now
        var next = await device.engine.cycle(.now).next
        for seconds in [30, 90, 210, 450, 750, 1_050] {
            #expect(next == start + .seconds(seconds))
            for _ in 0..<5 {
                clock.advance(by: .seconds(5))
                try await device.addNode()
                let looks = await keys.looks
                #expect(await device.engine.cycle(occasion).next == next)
                #expect((await keys.looks > looks) == (occasion != .due))
            }
            clock.advance(by: try #require(next) - clock.now)
            next = await device.engine.cycle().next
        }
    }

    /// The graph then doesn't wait for the time of the next look.
    @Test func keyThatAnEarlyLookFinds() async throws {
        let first = try await TestDevice(front, clock)
        try await first.addNode()
        #expect(await first.engine.cycle(.now).sent == 1)
        let keys = InMemoryGraphKeyStore()
        let device = try await TestDevice(front, clock, keys: keys)
        #expect(await device.engine.cycle(.now).next == clock.now + .seconds(30))
        await keys.add(testKeys())
        #expect(await device.engine.cycle(.flush).next == clock.now)
        #expect(await device.engine.cycle().hasDiscovered)
        #expect(try await device.store.nodes() == first.store.nodes())
    }

    // MARK: When things happen

    /// 30 seconds after a change, and otherwise longer and longer.
    @Test func discoveryIntervals() async throws {
        let device = try await TestDevice(front, clock)
        var gaps: [Duration] = []
        for number in 0..<8 {
            if number == 6 { try await device.addNode() }
            let cycle = await device.engine.cycle(number == 6 ? .flush : .due)
            #expect(cycle.hasDiscovered == (number != 6))
            let gap = try #require(cycle.next) - clock.now
            gaps.append(gap)
            clock.advance(by: gap)
        }
        #expect(gaps == [30, 60, 120, 240, 300, 300, 0, 30].map { .seconds($0) })
    }

    /// The user is probably at the other device, so more changes are to be expected.
    @Test func looksAgainSoonAfterAChangeOfAnotherDevice() async throws {
        let device = try await TestDevice(front, clock), other = try await TestDevice(front, clock)
        func gap() async throws -> Duration {
            let cycle = await device.engine.cycle(.due)
            #expect(cycle.hasDiscovered && cycle.error == nil)
            let gap = try #require(cycle.next) - clock.now
            clock.advance(by: gap)
            return gap
        }
        var gaps: [Duration] = []
        for number in 0..<6 {
            if number == 3 {
                try await other.addNode()
                #expect(await other.engine.cycle(.now).sent == 1)
            }
            gaps.append(try await gap())
        }
        #expect(gaps == [30, 60, 120, 30, 60, 120].map { .seconds($0) })
    }

    /// Changes are uploaded when no more have come for 3 seconds, when the
    /// oldest is 45 seconds old, when they are large, or when asked to.
    @Test func uploadTimes() async throws {
        let device = try await TestDevice(front, clock)
        _ = await device.engine.cycle()
        try await device.addNode()
        var cycle = await device.engine.cycle()
        #expect(cycle.sent == 0)
        #expect(cycle.next == clock.now + .seconds(3))
        clock.advance(by: .seconds(3))
        cycle = await device.engine.cycle()
        #expect(cycle.sent == 1)
        // Discovery follows an upload.
        #expect(cycle.hasDiscovered)

        var waited = 0
        repeat {
            try await device.addNode()
            cycle = await device.engine.cycle()
            clock.advance(by: .seconds(2))
            waited += 2
        } while cycle.sent == 0
        #expect(waited == 48)

        let data = DataContent.inline(Data(count: 3 * 1_024 * 1_024))
        for sent in [0, 2] {
            try await device.store.write { try $0.setData(data, of: try $0.createNode()) }
            #expect(await device.engine.cycle().sent == sent)
        }
        try await device.addNode()
        cycle = await device.engine.cycle(.flush)
        #expect(cycle.sent == 1)
        #expect(!cycle.hasDiscovered)
    }

    /// The status in the bucket is as old as the last change, which may be long ago.
    @Test func saysWhenItLookedLast() async throws {
        let device = try await TestDevice(front, clock)
        func line() async throws -> String {
            var state = try await GraphSyncState(of: device.store, nil)
            state.isConfigured = true
            let now = Date(timeIntervalSince1970: Double(clock.wall) / 1_000)
            return state.line(
                state.problems(of: device.store.directory, advice: .app, now: now), now: now)
        }
        #expect(try await line() == "Not synced yet")
        _ = try await device.engine.completeCycle()
        #expect(try await line() == "Up to date, just now")
        for _ in 1...3 {
            clock.advance(by: .seconds(3_600))
            #expect(try await line() == "Up to date, 1 hour ago")
            #expect(await device.engine.cycle().hasDiscovered)
            #expect(try await line() == "Up to date, just now")
        }
        // It looks, and can't.
        let looked = try await device.store.syncState().lastLook
        front.before { _, _ in
            throw ObjectStoreError.transport(
                code: URLError.notConnectedToInternet.rawValue, description: "offline", request: "GET")
        }
        clock.advance(by: .seconds(3_600))
        _ = await device.engine.cycle()
        #expect(try await device.store.syncState().lastLook == looked)
        #expect(try await line() == "No connection")
        front.before(nil)
        // Something came while it looked, which the next look finds.
        let began = clock.wall
        front.after { [clock] _, _ in clock.advance(by: .seconds(1)) }
        _ = await device.engine.cycle(.now)
        #expect(clock.wall > began)
        #expect(try await device.store.syncState().lastLook == began)
    }

    /// Another program asks.
    @Test func looksWhenItIsAsked() async throws {
        let (device, other) = (try await TestDevice(front, clock), try await TestDevice(front, clock))
        let client = try LogStore(
            at: device.store.directory, options: .test(now: { [clock] in clock.wall }))
        _ = try await device.engine.completeCycle()
        try await other.addNode()
        _ = try await other.engine.completeCycle()
        clock.advance(by: .seconds(1))
        #expect(await !device.engine.cycle().hasDiscovered)
        let newest = try await client.syncState().newestChange
        var request = try await client.requestLook()
        // It stays for the engine that looks next.
        #expect(await !device.engine.cycle(.flush).hasDiscovered)
        #expect(try await client.syncState().lookRequested == request)
        #expect(try await client.lookAnswer(to: request) == nil)
        #expect(await device.engine.cycle().hasDiscovered)
        #expect(try await client.lookAnswer(to: request) == LookAnswer(request: request))
        let state = try await client.syncState()
        #expect(state.lookRequested == nil && state.lastLook == clock.wall)
        #expect(state.newestChange > newest)
        #expect(await !device.engine.cycle().hasDiscovered)

        // A request that comes during a look can be about what that has missed.
        request = try await client.requestLook()
        let later = Shared<Int64?>(nil)
        front.after { _, _ in
            if later.value != nil { return }
            let request = try await client.requestLook()
            later.change { $0 = request }
        }
        #expect(await device.engine.cycle().hasDiscovered)
        front.after(nil)
        let second = try #require(later.value)
        #expect(second > request)
        #expect(try await client.lookAnswer(to: request) == LookAnswer(request: request))
        #expect(try await client.lookAnswer(to: second) == nil)
        #expect(await device.engine.cycle().hasDiscovered)
        // The first can still read an answer that is true for it.
        for asked in [request, second] {
            #expect(try await client.lookAnswer(to: asked) == LookAnswer(request: second))
        }

        // An upload that failed waits for its own time, unless a person asks. A look that fails is
        // tried once.
        try await device.addNode()
        let puts = Shared(0), all = Shared(0), isLost = Shared(false)
        front.before { request, _ in
            all.change { $0 += 1 }
            if request == .put { puts.change { $0 += 1 } }
            if request == .put || isLost.value { throw InMemoryObjectStore.Fault(.get).error }
        }
        _ = await device.engine.cycle(.now)
        let before = puts.value
        #expect(before > 0)
        clock.advance(by: .seconds(1))
        #expect(try await client.requestLookInPassing(unlessWithin: .zero))
        #expect(await device.engine.cycle().hasDiscovered)
        #expect(puts.value == before)
        isLost.change { $0 = true }
        clock.advance(by: .seconds(1))
        let looked = try await client.syncState().lastLook
        request = try await client.requestLook()
        #expect(await !device.engine.cycle().hasDiscovered)
        #expect(try await client.syncState().lastLook == looked)
        #expect(try await client.lookAnswer(to: request)?.problem != nil)
        let requests = all.value
        _ = await device.engine.cycle()
        #expect(all.value == requests)
    }

    /// Also if the changes got there and the status, which announces them, didn't.
    @Test func aLookDoesntEndTheWaitOfAnUpload() async throws {
        let device = try await TestDevice(front, clock)
        _ = try await device.engine.completeCycle()
        try await device.addNode()
        let puts = Shared(0)
        front.before { request, key in
            guard request == .put else { return }
            puts.change { $0 += 1 }
            if key.contains("/devices/") { throw InMemoryObjectStore.Fault(.put).error }
        }
        #expect(await device.engine.cycle(.now).error != nil)
        let before = puts.value
        #expect(before > 0)
        // A new change would be sent by now.
        clock.advance(by: .seconds(4))
        #expect(try await device.store.requestLookInPassing(unlessWithin: .zero))
        #expect(await device.engine.cycle().hasDiscovered)
        #expect(puts.value == before)
        clock.advance(by: .seconds(26))
        _ = await device.engine.cycle()
        #expect(puts.value > before)
    }

    /// Each look answers what was asked before it began, also the first of an engine, and the one
    /// after an upload.
    @Test(arguments: [false, true]) func answersWhatWasAskedDuringTheCycle(isUpload: Bool) async throws {
        let device = try await TestDevice(front, clock)
        if isUpload {
            _ = try await device.engine.completeCycle()
            try await device.addNode()
        }
        let request = Shared<Int64?>(nil)
        front.before { [store = device.store] kind, key in
            if request.value != nil || isUpload && !(kind == .put && key.contains("/ops/")) { return }
            let asked = try await store.requestLook()
            request.change { $0 = asked }
        }
        #expect(await device.engine.cycle(.now).hasDiscovered)
        let asked = try #require(request.value)
        #expect(try await device.store.lookAnswer(to: asked) == LookAnswer(request: asked))
    }

    /// What is shown of the graph doesn't wait for an upload that follows the look.
    @Test func showsARefusedLookWithItsAnswer() async throws {
        let device = try await TestDevice(front, clock)
        _ = try await device.engine.completeCycle()
        try await device.addNode()
        let request = try await device.store.requestLook(), shown = Shared<[String]?>(nil)
        front.before { [store = device.store] _, _ in
            if try await store.lookAnswer(to: request) != nil {
                let errors = try await store.syncState().lastErrors
                shown.change { $0 = $0 ?? errors }
            } else {
                throw ObjectStoreError.http(
                    status: 403, code: "AccessDenied", message: nil, request: "GET")
            }
        }
        #expect(await device.engine.cycle(.now).sent == 1)
        let errors = try #require(shown.value)
        #expect(errors.count == 1 && errors[0].contains("(HTTP 403, AccessDenied)"), "\(errors)")
    }

    /// The time of the last look, which can be later then, answers nothing.
    @Test func answersAlsoAfterTheClockWasSetBack() async throws {
        let device = try await TestDevice(front, clock)
        _ = try await device.engine.completeCycle()
        try await device.store.recordLook(began: clock.wall + 300_000)
        let request = try await device.store.requestLook()
        #expect(try await device.store.lookAnswer(to: request) == nil)
        #expect(await device.engine.cycle().hasDiscovered)
        #expect(try await device.store.lookAnswer(to: request) == LookAnswer(request: request))
        #expect(try await device.store.syncState().lastLook == clock.wall)
    }

    /// The configuration names another bucket, so this engine doesn't look.
    @Test func answersIfItMayNotLook() async throws {
        let first = try await TestDevice(front, clock)
        _ = try await first.engine.completeCycle()
        let device = try await TestDevice(
            front, clock, at: try first.copy(),
            remote: SyncRemote(endpoint: "https://other.example", bucket: "b", prefix: ""))
        let request = try await device.store.requestLook()
        #expect(await !device.engine.cycle().hasDiscovered)
        #expect(try await device.store.lookAnswer(to: request)?.problem?.contains("(remote-changed)") == true)
    }

    /// Somebody who opens the app again and again asks for one look.
    @Test func asksAgainOnlyAfterAWhile() async throws {
        let device = try await TestDevice(front, clock)
        _ = try await device.engine.completeCycle()
        let requests = await bucket.requestCounts
        for _ in 1...20 {
            clock.advance(by: .seconds(1))
            #expect(try await !device.store.requestLookInPassing(unlessWithin: .seconds(30)))
            _ = await device.engine.cycle()
        }
        #expect(await bucket.requestCounts == requests)
        clock.advance(by: .seconds(20))
        #expect(try await device.store.requestLookInPassing(unlessWithin: .seconds(30)))
        let request = try #require(try await device.store.syncState().lookRequested)
        #expect(try await !device.store.requestLookInPassing(unlessWithin: .seconds(30)))
        #expect(try await device.store.syncState().lookRequested == request)
        #expect(try await device.store.requestLook() == request + 1)
    }

    /// An upload can take long, and whoever asked for a look doesn't wait for it, also if the look
    /// couldn't read all.
    @Test(arguments: [false, true]) func answersBeforeItSends(fails: Bool) async throws {
        let (device, other) = (try await TestDevice(front, clock), try await TestDevice(front, clock))
        for device in [other, device] { _ = try await device.engine.completeCycle() }
        for device in [other, device] { try await device.addNode() }
        #expect(await other.engine.cycle(.now).sent == 1)
        clock.advance(by: .seconds(1))
        let looked = try await device.store.syncState().lastLook
        let request = try await device.store.requestLook()
        let answers = Shared<[LookAnswer?]>([])
        front.before { [store = device.store] kind, key in
            if fails, kind == .get, key.contains("/ops/") { throw InMemoryObjectStore.Fault(.get).error }
            guard kind == .put, key.contains("/ops/") else { return }
            let answer = try await store.lookAnswer(to: request)
            answers.change { $0.append(answer) }
        }
        _ = await device.engine.cycle(.now)
        #expect(answers.value.count == 1)
        #expect(answers.value.allSatisfy { $0 != nil && ($0?.problem != nil) == fails })
        if fails { #expect(try await device.store.syncState().lastLook == looked) }
    }

    @Test func sendsAlthoughTheTimeOfALookCantBeWritten() async throws {
        let device = try await TestDevice(front, clock)
        _ = try await device.engine.completeCycle()
        try await device.store.run(
            """
            CREATE TRIGGER refuse BEFORE INSERT ON sync_state WHEN NEW.key = 'looked_ms'
            BEGIN SELECT RAISE(ABORT, 'refused'); END
            """)
        let looked = try await device.store.syncState().lastLook
        clock.advance(by: .seconds(1))
        try await device.addNode()
        #expect(await device.engine.cycle(.now).errors == [])
        #expect(try await device.store.syncState().lastLook == looked)
        #expect(try await device.store.unsentChanges().count == 0)
    }

    /// Of a graph in another bucket, nobody has looked yet. Who asked for a look gets one there.
    @Test func forgetsTheLastLookIntoAnotherBucket() async throws {
        let device = try await TestDevice(front, clock)
        _ = try await device.engine.completeCycle()
        #expect(try await device.store.syncState().lastLook != nil)
        try await device.store.setActivity(EngineActivity(nextTry: 5))
        let request = try await device.store.requestLook()
        let other = SyncRemote(endpoint: "https://other.example", bucket: "b", prefix: "")
        try await device.store.move(to: other)
        #expect(try await device.store.syncState().lastLook == nil)
        #expect(try await device.store.syncText("activity") == nil)
        #expect(try await device.store.lookAnswer(to: request) == nil)

        let moved = try await TestDevice(
            InMemoryObjectStore(), clock, at: try device.copy(), remote: other)
        _ = try await moved.engine.completeCycle()
        #expect(try await moved.store.lookAnswer(to: request) == LookAnswer(request: request))
    }

    /// A cycle with nothing to do makes no request and no commit. Otherwise the
    /// engine would wake itself for ever.
    @Test func restsWhenNothingIsDue() async throws {
        let device = try await TestDevice(front, clock)
        try await device.addNode()
        _ = await device.engine.cycle(.now)
        let commits = Shared(0)
        device.didCommit.change { $0 = { commits.change { $0 += 1 } } }
        let requests = await bucket.requestCounts
        for _ in 0..<3 { _ = await device.engine.cycle() }
        #expect(await bucket.requestCounts == requests)
        #expect(commits.value == 0)
    }

    /// Changes that may not be sent yet don't wake the engine.
    @Test(arguments: ["repair", "joining"], [1, 3])
    func restsWhileItMayNotUpload(reason: String, count: Int) async throws {
        let device = try await TestDevice(front, clock)
        _ = await device.engine.cycle(.now)
        for _ in 0..<count {
            // Three of them are uploaded without waiting.
            try await device.store.write {
                try $0.setData(.inline(Data(count: 2 * 1_024 * 1_024)), of: try $0.createNode())
            }
        }
        try await device.store.run(reason == "repair"
            ? "INSERT INTO sync_state VALUES ('repair', 1)"
            : "INSERT INTO meta VALUES ('maintenance', 'joining')")
        failListings()
        for _ in 0..<4 {
            let next = try #require(await device.engine.cycle().next)
            #expect(next - clock.now >= .seconds(30))
            clock.advance(by: next - clock.now)
        }
        try await device.store.run(reason == "repair"
            ? "UPDATE sync_state SET value = 2 WHERE key = 'repair'"
            : "DELETE FROM meta WHERE key = 'maintenance'")
        front.before(nil)
        #expect(await device.engine.cycle().sent == count)
    }

    /// Then a repair can't find out what the bucket lacks.
    func failListings() {
        front.before { request, key in
            if request == .list, key.hasSuffix("/ops/v1/") {
                throw InMemoryObjectStore.Fault(.list).error
            }
        }
    }

    /// An upload ends although a program goes on writing, and what it wrote
    /// meanwhile is sent later.
    @Test func steadyWriter() async throws {
        let device = try await TestDevice(front, clock)
        _ = await device.engine.cycle(.now)
        try await device.addNode()
        let segments = Shared(0)
        front.before { request, key in
            guard request == .put, key.contains("/ops/v1/") else { return }
            if segments.change({ $0 += 1; return $0 }) < 50 { try await device.addNode() }
        }
        #expect(await device.engine.cycle(.flush).sent == 1)
        #expect(segments.value == 1)
        front.before(nil)
        #expect(await device.engine.cycle(.flush).sent == 1)
        #expect(try await device.store.unsentChanges().count == 0)
    }

    /// What went wrong is said until the same work succeeds, also by cycles in
    /// which nothing is due.
    @Test func errorsStay() async throws {
        let device = try await TestDevice(front, clock)
        _ = await device.engine.cycle(.now)
        let error = InMemoryObjectStore.Fault(.put).error
        func lastError() async throws -> String? { try await device.store.syncText("last_error") }
        front.before { _, _ in throw error }
        clock.advance(by: .seconds(300))
        #expect(await device.engine.cycle().error != nil)
        for _ in 0..<2 {
            #expect(await device.engine.cycle().error != nil)
            #expect(try await lastError() != nil)
        }
        // A discovery that succeeds says nothing about an upload that failed.
        try await device.addNode()
        #expect(await device.engine.cycle(.flush).error != nil)
        front.before { request, _ in if request == .put { throw error } }
        #expect(await device.engine.cycle(.now).hasDiscovered)
        #expect(try await lastError() != nil)
        #expect(await device.engine.cycle().error != nil)
        clock.advance(by: .seconds(30))
        try await device.addNode()
        _ = await device.engine.cycle()
        clock.advance(by: .seconds(30))
        let puts = await bucket.requestCounts[.put]
        let discovery = await device.engine.cycle()
        #expect(discovery.hasDiscovered)
        #expect(await bucket.requestCounts[.put] == puts)
        #expect(discovery.error != nil)
        front.before(nil)
        // Nor an upload about a discovery.
        front.before { request, key in if request == .get { throw error } }
        clock.advance(by: .seconds(60))
        let cycle = await device.engine.cycle()
        #expect(cycle.sent == 2)
        #expect(cycle.error != nil)
        front.before(nil)
        #expect(await device.engine.cycle(.now).error == nil)
        #expect(try await lastError() == nil)
    }

    /// A new engine begins at least once a day on iOS. What went wrong before it goes once it has
    /// tried the same work, so the time since when syncing fails goes on.
    @Test func errorsOutliveTheEngine() async throws {
        var device = try await TestDevice(front, clock)
        func since() async throws -> Int64? { try await device.store.syncState().failingSince }
        func replace() async throws {
            clock.advance(by: .seconds(40_000))
            device = try await TestDevice(front, clock, at: device.copy())
        }
        #expect(try await device.engine.completeCycle().error == nil)
        let content = try device.store.content(Data(repeating: 1, count: 3_000))
        try await device.store.write { try $0.setData(content, of: try $0.createNode()) }
        let file = try #require(content.hash).hex
        front.before { request, key in
            if request == .put, key.contains("/blobs/") { throw InMemoryObjectStore.Fault(.put).error }
        }
        #expect(try await device.engine.completeCycle().error?.contains(file) == true)
        let start = try #require(try await since())
        for _ in 0..<3 {
            try await replace()
            // The rest works, and the file comes after it.
            #expect(await device.engine.cycle(.now).error?.contains(file) == true)
            #expect(try await since() == start)
            let cycle = try await device.engine.completeCycle()
            #expect(cycle.errors.count == 1 && cycle.error?.contains(file) == true)
            #expect(try await since() == start)
        }

        // Without a network, it is another error.
        try await replace()
        front.before { _, _ in throw InMemoryObjectStore.Fault(.list).error }
        let offline = await device.engine.cycle(.now)
        #expect(offline.errors.count > 1 && offline.errors.last?.contains(file) == true)
        front.before(nil)
        try await replace()
        // It only sends what it can, and looks for nothing.
        #expect(await device.engine.cycle(.flush).errors.isEmpty == false)
        #expect(try await since() == start)
        #expect(try await device.engine.completeCycle().error == nil)
        #expect(try await since() == nil)
    }

    /// Time in which nothing was tried doesn't count for a failure: a Mac slept, also if it woke for a
    /// try now and then, or no service ran.
    @Test func failuresOfASleepingMac() async throws {
        func begin(at directory: URL? = nil) async throws -> TestDevice {
            try await TestDevice(front, clock, at: directory) { $0.leavesOutGaps = true }
        }
        var device = try await begin()
        func since() async throws -> Int64? { try await device.store.syncState().failingSince }
        let isAsleep = Shared(false)
        front.before { [clock] _, _ in
            // During a request.
            if isAsleep.value { clock.advance(by: .seconds(200_000)) }
            isAsleep.change { $0 = false }
            throw InMemoryObjectStore.Fault(.list).error
        }
        #expect(await device.engine.cycle(.now).error != nil)
        var start = try #require(try await since())
        // Awake for five hours.
        for _ in 0..<60 {
            clock.advance(by: .seconds(300))
            _ = await device.engine.cycle()
            #expect(try await since() == start)
        }
        // The longest gap that counts, and one that doesn't.
        clock.advance(by: .seconds(1_800))
        _ = await device.engine.cycle()
        #expect(try await since() == start)
        clock.advance(by: .seconds(1_801))
        _ = await device.engine.cycle()
        start += 1_801_000
        #expect(try await since() == start)
        // A weekend.
        for hour in 1...60 {
            clock.advance(by: .seconds(3_600))
            _ = await device.engine.cycle()
            #expect(try await since() == start + Int64(hour) * 3_600_000)
        }
        isAsleep.change { $0 = true }
        clock.advance(by: .seconds(300))
        #expect(await device.engine.cycle(.now).error != nil)
        #expect(try await since() == start + 416_000_000)
        // Without a service.
        clock.advance(by: .seconds(200_000))
        device = try await begin(at: device.copy())
        _ = await device.engine.cycle()
        #expect(try await since() == start + 616_000_000)
        front.before(nil)
        #expect(await device.engine.cycle(.now).error == nil)
        #expect(try await since() == nil)
    }

    /// What an engine records of each kind of work goes when a later one succeeds with that kind.
    @Test func recordedErrorsEndWithTheirWork() async throws {
        var device = try await TestDevice(front, clock)
        func replace() async throws {
            clock.advance(by: .seconds(100))
            device = try await TestDevice(front, clock, at: device.copy())
        }
        func since() async throws -> Int64? { try await device.store.syncState().failingSince }
        #expect(try await device.engine.completeCycle().error == nil)

        // Nothing is to be sent, and a flush looks for nothing.
        try await device.store.setLastErrors(["looking (x)"], kinds: ["discovery"])
        let first = try #require(try await since())
        for _ in 0..<2 {
            try await replace()
            #expect(await device.engine.cycle(.flush).errors == ["looking (x)"])
            #expect(try await since() == first)
        }
        #expect(await device.engine.cycle(.now).errors.isEmpty)
        #expect(try await since() == nil)

        let content = try device.store.content(Data(repeating: 1, count: 3_000))
        try await device.store.write { try $0.setData(content, of: try $0.createNode()) }
        try await device.addNode()
        let file = "the file \(try #require(content.hash).hex) (x)"
        let kinds = [
            "database", "updating", "applying", "discovery", "upload", "files", "repair", "rejoining",
        ]
        try await device.store.setLastErrors(kinds.map { $0 == "files" ? file : "\($0) (x)" }, kinds: kinds)
        let start = try #require(try await since())
        // The changes wait for their quiet time, so neither they nor the file are tried.
        for _ in 0..<2 {
            try await replace()
            #expect(await device.engine.cycle().errors == ["upload (x)", file])
            #expect(try await device.store.syncState().lastErrorKinds == ["upload", "files"])
            #expect(try await since() == start)
        }
        // An upload that fails is the news of its kind, and says nothing of the file.
        try await replace()
        front.before { request, _ in
            if request == .put { throw InMemoryObjectStore.Fault(.put).error }
        }
        let failed = await device.engine.cycle(.now).errors
        #expect(failed.count == 2 && failed.last == file && failed.first?.contains("(x)") == false)
        front.before(nil)
        try await replace()
        #expect(await device.engine.cycle(.now).errors == [file])
        #expect(try await since() == start)
        #expect(try await device.engine.completeCycle().errors.isEmpty)
        #expect(try await since() == nil)
        #expect(try await device.store.syncText("last_error_kinds") == nil)
    }

    /// Those of an older version have no kinds, and one more line than kinds fits none.
    @Test func recordedErrorsWithoutKinds() async throws {
        let device = try await TestDevice(front, clock)
        #expect(try await device.engine.completeCycle().error == nil)
        try await device.addNode()
        for kinds in [[], ["upload"], ["upload", "polishing"]] {
            try await device.store.setLastErrors(["a (x)", "b (y)"], kinds: kinds)
            let flushed = try await TestDevice(front, clock, at: device.copy())
            front.before { _, _ in throw InMemoryObjectStore.Fault(.list).error }
            // They count as those of a discovery, which now fails in another way.
            let failed = await flushed.engine.cycle().errors
            #expect(failed.count == (kinds.count == 2 ? 2 : 1) && !failed.contains("b (y)"))
            front.before(nil)
            let next = try await TestDevice(front, clock, at: device.copy())
            #expect(await next.engine.cycle().errors == (kinds.count == 2 ? ["a (x)"] : []))
        }
    }

    /// Two devices, of which the second one lacks these files and is to have them all.
    private func devicesWithFiles(
        _ count: Int, change: (inout EngineOptions) -> Void = { _ in }
    ) async throws -> (TestDevice, TestDevice) {
        let a = try await TestDevice(front, clock)
        let b = try await TestDevice(front, clock, fetches: 4, change: change)
        try await a.store.write { transaction in
            for i in 0..<count {
                let content = try a.store.content(Data(repeating: UInt8(i), count: 2_000))
                try transaction.setData(content, of: try transaction.createNode())
            }
        }
        for device in [a, b] { #expect(try await device.engine.completeCycle().error == nil) }
        try await b.store.keepAllFiles(true)
        return (a, b)
    }

    /// Discovery works, and no request for a file gets an answer. The status says so until one
    /// comes, also that of the next engine.
    @Test(.timeLimit(.forHangs)) func filesThatDoNotCome() async throws {
        let cycles = Shared(0)
        let (_, device) = try await devicesWithFiles(3) {
            $0.now = { .now }
            $0.sleep = { try await Task.sleep(for: $0) }
            $0.didCycle = { _ in cycles.change { $0 += 1 } }
        }
        let isLost = Shared(true)
        front.before { request, key in
            guard request == .get, key.contains("/blobs/"), isLost.value else { return }
            // Not before the first cycle is over. The next one would come after 30 seconds.
            while cycles.value == 0 { try await Task.sleep(for: .milliseconds(1)) }
            throw InMemoryObjectStore.Fault(.get).error
        }
        let store = device.store
        func problems() async throws -> [SyncProblem] {
            try await GraphSyncState(of: store, nil).problems(
                of: store.directory, advice: .app,
                now: Date(timeIntervalSince1970: Double(clock.wall) / 1_000))
        }
        let running = Task { await device.engine.run() }
        defer { running.cancel() }
        try await eventually { try await !problems().isEmpty }
        let problem = try #require(try await problems().first)
        #expect(problem.short == "No connection" && problem.kind == .waits, "\(problem)")
        #expect(problem.text.contains(/^syncing the graph failed: Couldn't download a file that this device keeps: Could not reach object storage for .*\(NSURLErrorDomain -\d+\) \(sync-error\)$/), "\(problem.text)")
        #expect(try await store.wants().allSatisfy { $0.error == nil && $0.attempts == 0 })
        #expect(try await store.syncState().lastErrorKinds == ["downloads"])
        let (first, second) = (try device.copy(), try device.copy())
        isLost.change { $0 = false }
        await device.engine.wake(.now)
        // The first file that comes ends the problem, and the others may take longer.
        try await eventually { try await problems().count + store.wants().count == 0 }
        await device.engine.stop()
        await running.value

        let next = try await TestDevice(front, clock, at: first)
        #expect(try await next.engine.completeCycle().errors.count == 1)
        #expect(try await next.engine.serveWants() == nil)
        #expect(try await next.engine.completeCycle().errors == [])
        // Nor does it stay if nobody wants them any more.
        let other = try await TestDevice(front, clock, at: second)
        isLost.change { $0 = true }
        #expect(try await other.engine.completeCycle().errors.count == 1)
        #expect(try await other.engine.serveWants() == nil)
        try await other.store.keepAllFiles(false)
        #expect(try await other.engine.completeCycle().errors.count == 1)
        #expect(try await other.engine.serveWants() == nil)
        #expect(try await other.engine.completeCycle().errors == [])
    }

    /// A listing that would never end is reported, and isn't taken for complete. The edits go in
    /// the same cycle, and the next one lists again.
    @Test func editsGoThoughNoListingWorks() async throws {
        let device = try await TestDevice(front, clock)
        #expect(try await device.engine.completeCycle().error == nil)
        let listed = try await device.store.syncState().lastListing
        #expect(listed != nil)
        front.repeatsPages.change { $0 = true }
        clock.advance(by: .seconds(86_400))
        try await device.addNode()
        let cycle = await device.engine.cycle(.now)
        #expect(cycle.error?.contains("Unexpected response from object storage: the listing") == true)
        #expect(cycle.error?.contains("(endless-listing)") == true)
        #expect(cycle.sent == 1)
        #expect(try await device.store.syncState().lastListing == listed)

        front.repeatsPages.change { $0 = false }
        #expect(try await device.engine.completeCycle().error == nil)
        #expect(try await device.store.syncState().lastListing != listed)
    }

    /// After many failures in a row, only the next discovery lets pinned files go on.
    @Test func filesGoOnAfterADiscovery() async throws {
        let (_, device) = try await devicesWithFiles(40)
        let isLost = Shared(true), requests = Shared(0)
        front.before { request, key in
            guard request == .get, key.contains("/blobs/") else { return }
            requests.change { $0 += 1 }
            if isLost.value { throw InMemoryObjectStore.Fault(.get).error }
        }
        #expect(try await device.engine.serveWants() == nil)
        isLost.change { $0 = false }
        let before = requests.value
        #expect(try await device.engine.serveWants() == nil)
        #expect(requests.value == before)
        #expect(try await device.engine.completeCycle().hasDiscovered)
        #expect(try await device.engine.serveWants() == nil)
        #expect(try await device.store.wants() == [])
        #expect(requests.value == before + 40)
    }

    /// Another program writes for longer than the engine waits, just as changes have arrived.
    /// However often that happens, they count neither as read nor as damaged.
    @Test func databaseThatStaysBusy() async throws {
        let a = try await TestDevice(front, clock)
        let b = try await TestDevice(front, clock, ofStore: { $0.betweenTries = {} })
        #expect(try await b.engine.completeCycle().error == nil)
        for _ in 0..<2 {
            try await a.addNode()
            #expect(try await a.engine.completeCycle().error == nil)
        }
        let holder = Mutex(try SQLiteConnection(
            path: b.store.directory.appending(path: LogStore.databaseFileName).path,
            create: false))
        let fetched = Shared(0)
        front.after { request, key in
            guard request == .get, key.contains("/ops/v1/") else { return }
            if fetched.change({ $0 += 1; return $0 }) == 1 {
                try holder.withLock { try $0.execute("BEGIN IMMEDIATE") }
            }
        }
        for _ in 0..<3 {
            fetched.change { $0 = 0 }
            let error = try #require(try await b.engine.completeCycle().error)
            #expect("\(error)".contains("locked"), "\(error)")
            #expect(fetched.value > 0)
            try holder.withLock { try $0.execute("ROLLBACK") }
            #expect(try await b.store.changeIDs() == [])
            clock.advance(by: .seconds(60))
        }
        front.after(nil)
        #expect(try await b.engine.completeCycle().error == nil)
        #expect(try await b.store.notices() == [])
        #expect(try await b.store.contents() == a.store.contents())
    }

    /// An engine says what is wrong now, and not also what was wrong before with the same work.
    @Test func newErrorsReplaceOldOnes() async throws {
        let device = try await TestDevice(front, clock)
        #expect(try await device.engine.completeCycle().error == nil)
        try await device.store.setLastErrors(["offline (x)"], kinds: ["discovery"])
        let start = try await device.store.syncState().failingSince
        clock.advance(by: .seconds(90_000))
        let lacking = try await TestDevice(
            front, clock, at: device.copy(), keys: InMemoryGraphKeyStore())
        let errors = await lacking.engine.cycle(.now).errors
        #expect(errors.count == 1 && errors[0].contains("(key-needed)"), "\(errors)")
        #expect(try await lacking.store.syncState().failingSince == start)
    }

    /// This device's status is gone or damaged, and is there again after the
    /// next discovery, without a new change.
    @Test(arguments: [false, true]) func lostStatus(isJunk: Bool) async throws {
        let device = try await TestDevice(front, clock)
        try await device.addNode()
        _ = await device.engine.cycle(.now)
        let remote = RemoteGraph(store: bucket, prefix: "", keys: testKeys())
        let id = try await device.store.deviceID()
        let key = remote.key(.status(id))
        if isJunk {
            try await bucket.put(key, .data(Data("nonsense".utf8)))
        } else {
            try await bucket.delete(key)
        }
        clock.advance(by: .seconds(300))
        #expect(await device.engine.cycle().error == nil)
        guard case .found(let version) = try await remote.status(of: id),
            case .valid(let status) = version.content
        else {
            Issue.record("the status was not written")
            return
        }
        // Others have read that far.
        #expect(status.count == 1)
        #expect(status.lastIDs.count == 1)
        #expect(try await device.store.readTo(id) == 1)

        // Also if the bucket has lost the end of the log.
        for lost in await bucket.keys where lost == key || lost.contains("/ops/v1/") {
            try await bucket.delete(lost)
        }
        let again = try await TestDevice(front, clock, at: try device.copy())
        try await again.addNode()
        #expect(await again.engine.cycle(.flush).sent == 1)
        guard case .found(let next) = try await remote.status(of: id),
            case .valid(let after) = next.content
        else { throw Stopped() }
        #expect(after.count == 2)
        #expect(try await again.store.readTo(id) == 2)
    }

    /// After the status was lost, what a copy of this database wrote meanwhile is
    /// read, and the count goes on after it, so that others miss nothing.
    @Test func ownLogAfterALostStatus() async throws {
        let device = try await TestDevice(front, clock)
        for _ in 0..<2 { try await device.addNode() }
        _ = await device.engine.cycle(.now)
        let copy = try await TestDevice(front, clock, at: try device.copy())
        let remote = RemoteGraph(store: bucket, prefix: "", keys: testKeys())
        let key = remote.key(.status(try await device.store.deviceID()))
        try await bucket.delete(key)
        try await copy.addNode()
        #expect(await copy.engine.cycle(.flush).sent == 1)
        try await bucket.delete(key)
        for _ in 0..<2 { try await device.addNode() }
        #expect(await device.engine.cycle(.flush).sent == 2)
        #expect(try await device.store.nodes().count == 6)
        guard case .found(let version) = try await remote.status(
            of: try await device.store.deviceID()), case .valid(let status) = version.content
        else { throw Stopped() }
        // Its own segment too, whose status was refused at first.
        #expect(status.count == 6)
        #expect(try await device.store.readTo(status.device) == 6)

        // While something can't be fetched, no status passes it.
        try await bucket.delete(key)
        try await copy.addNode()
        #expect(await copy.engine.cycle(.flush).sent == 1)
        try await bucket.delete(key)
        try await device.addNode()
        front.before { request, key in
            if request == .get, key.contains("/ops/v1/") {
                throw InMemoryObjectStore.Fault(.get).error
            }
        }
        let failed = await device.engine.cycle(.flush)
        #expect(failed.sent == 0)
        #expect(failed.error?.contains("own-log-unread") == true)
        #expect(await bucket.object(key) == nil)
        front.before(nil)
        // An engine that starts anew goes on in the same way.
        let again = try await TestDevice(front, clock, at: try device.copy())
        #expect(await again.engine.cycle(.now).sent == 1)
        #expect(try await again.store.nodes().count == 8)
        #expect(try await again.store.readTo(status.device) == 8)
    }

    /// A last id that was known before its change arrived, so that no change got
    /// a new number.
    @Test func namesWhatArrivedLate() async throws {
        let first = try await TestDevice(front, clock), second = try await TestDevice(front, clock)
        try await first.addNode()
        _ = await first.engine.cycle(.now)
        front.before { request, key in
            if request == .get, key.contains("/ops/v1/") {
                throw InMemoryObjectStore.Fault(.get).error
            }
        }
        _ = await second.engine.cycle(.now)
        front.before(nil)
        for _ in 0..<2 {
            clock.advance(by: .seconds(3_600))
            _ = await second.engine.cycle()
        }
        let remote = RemoteGraph(store: bucket, prefix: "", keys: testKeys())
        guard case .found(let version) = try await remote.status(of: try await second.store.deviceID()),
            case .valid(let status) = version.content
        else { throw Stopped() }
        #expect(status.lastIDs == [try await first.store.changeID(1)])
    }

    /// Changes that waited for an update apply once the graph can be written.
    @Test(arguments: ["rebuilding", "migrating"])
    func updateDuringMaintenance(maintenance: String) async throws {
        let device = try await TestDevice(front, clock)
        try await device.addNode()
        try await device.store.run("""
            DELETE FROM node;
            UPDATE change SET state = 2, previous = NULL, device = NULL, hlc_wall = NULL,
              hlc_counter = NULL;
            INSERT INTO meta VALUES ('maintenance', '\(maintenance)');
            """)
        var cycle = await device.engine.cycle()
        if maintenance == "migrating" {
            #expect(cycle.updatedDevices == [])
            try await device.store.run("DELETE FROM meta WHERE key = 'maintenance'")
            cycle = await device.engine.cycle()
        }
        #expect(cycle.error == nil)
        #expect(cycle.updatedDevices == [try await device.store.deviceID()])
        #expect(try await device.store.nodes().count == 2)
        // It stays until the user dismisses it.
        _ = await device.engine.cycle(.now)
        let notices = try await device.store.notices().filter { $0.hasPrefix("applied after update") }
        #expect(notices.count == 1)
        #expect(notices.first?.contains("this device") == true)
        _ = try await device.store.dismissNotices()
        _ = await device.engine.cycle(.now)
        #expect(try await device.store.notices() == [])
    }

    /// A status that no reader would take: it isn't uploaded, and the user learns why.
    @Test func statusThatIsTooLarge() async throws {
        let device = try await TestDevice(front, clock) {
            $0.program = String(repeating: "x", count: 1_100_000)
        }
        try await device.addNode()
        #expect(await device.engine.cycle(.now).error?.contains("(object-too-large)") == true)
        #expect(try await device.store.syncText("last_error")?.contains("(object-too-large)") == true)
        let key = "\(testGraph.hex)/devices/v1/\(try await device.store.deviceID().hex)"
        #expect(try await bucket.head(key)?.size == nil)
    }

    /// A segment that can't be fetched at all: nothing is reported as missing,
    /// and the error stays until it can.
    @Test func segmentThatCannotBeFetched() async throws {
        let first = try await TestDevice(front, clock), second = try await TestDevice(front, clock)
        try await first.addNode()
        _ = await first.engine.cycle(.now)
        let key = try #require(await bucket.keys.first { $0.contains("/ops/v1/") })
        front.before { request, asked in
            guard request == .get, asked == key else { return }
            throw ObjectStoreError.http(
                status: 403, code: "AccessDenied", message: nil, request: "GET")
        }
        for _ in 0..<3 {
            _ = await second.engine.cycle()
            let error = try #require(try await second.store.syncText("last_error"))
            #expect(error.contains(String(key.drop { $0 != "/" }.dropFirst())))
            #expect(error.contains("AccessDenied"))
            clock.advance(by: .seconds(20))
        }
        #expect(try await second.store.syncState().lastListing == nil)
        #expect(try await second.store.notices() == [])
        front.before(nil)
        #expect(await second.engine.cycle(.now).error == nil)
        #expect(try await second.store.syncState().lastListing != nil)
    }

    /// Failures are retried less and less often, but each hour, until the bucket answers
    /// again.
    @Test func backoff() async throws {
        let device = try await TestDevice(front, clock)
        _ = await device.engine.cycle(.now)
        try await device.addNode()
        _ = await device.engine.cycle()
        let error = InMemoryObjectStore.Fault(.put).error
        front.before { request, _ in if request != .get { throw error } }
        var times: [Duration] = []
        let start = clock.now
        while times.count < 10 {
            let puts = Shared(0)
            front.before { request, _ in
                if request != .get { puts.change { $0 += 1 }; throw error }
            }
            let cycle = await device.engine.cycle()
            if puts.value > 0 {
                times.append(clock.now - start)
                #expect(cycle.error?.contains("network connection was lost") == true)
                #expect(try await device.store.syncText("last_error") == cycle.error)
            }
            clock.advance(by: max(.zero, try #require(cycle.next) - clock.now))
        }
        #expect(times == [3, 33, 93, 213, 453, 933, 1_893, 3_813, 7_413, 11_013].map {
            .seconds($0)
        })
        front.before(nil)
        let cycle = await device.engine.cycle(.now)
        #expect(cycle.sent == 1)
        #expect(try await device.store.syncText("last_error") == nil)
    }

    /// Nothing is sent or read while something else has to come first.
    @Test func waitsForOthers() async throws {
        for change in [
            "UPDATE meta SET value = 'local' WHERE key = 'mode'",
            "INSERT INTO meta VALUES ('maintenance', 'migrating')",
        ] {
            let device = try await TestDevice(front, clock)
            try await device.addNode()
            try await device.store.run(change)
            #expect(await device.engine.cycle(.now).state == .waiting)
            #expect(await device.engine.cycle(.flush).sent == 0)
            #expect(await bucket.requestCounts == [:])
        }
        let device = try await TestDevice(front, clock)
        try await device.addNode()
        try await device.store.run("INSERT INTO sync_state VALUES ('repair', 1)")
        failListings()
        // It reads, and sends nothing.
        #expect(await device.engine.cycle(.now).hasDiscovered)
        #expect(await device.engine.cycle(.flush).sent == 0)
        #expect(await bucket.keys == [])
    }

    @Test func retiredDevice() async throws {
        let device = try await TestDevice(front, clock)
        try await device.addNode()
        _ = await device.engine.cycle(.now)
        let remote = RemoteGraph(store: bucket, prefix: "", keys: testKeys())
        let id = try await device.store.deviceID()
        guard case .found(let version) = try await remote.status(of: id),
            case .valid(var status) = version.content
        else { throw Stopped() }
        status.retired = .init(wall: clock.wall, by: testDevice(1))
        _ = try await remote.write(status, over: version.etag)
        try await device.addNode()
        var cycle = await device.engine.cycle(.now)
        #expect(cycle.state == .retired)
        #expect(cycle.error?.contains("device-retired") == true)
        let requests = await bucket.requestCounts
        cycle = await device.engine.cycle(.now)
        #expect(cycle.next == nil)
        #expect(await device.engine.cycle(.flush).state == .retired)
        #expect(try await device.engine.serveWants() == nil)
        #expect(await bucket.requestCounts == requests)
        #expect(try await device.store.unsentChanges().count == 1)
    }

    /// Nobody told the device, and nobody else keeps a record of it.
    @Test func retirementThatItNeverRead() async throws {
        let device = try await TestDevice(front, clock)
        try await device.addNode()
        _ = await device.engine.cycle(.now)
        let remote = RemoteGraph(store: bucket, prefix: "", keys: testKeys())
        let id = try await device.store.deviceID()
        guard case .found(let version) = try await remote.status(of: id),
            case .valid(var status) = version.content
        else { throw Stopped() }
        status.retired = .init(wall: clock.wall, by: testDevice(1))
        _ = try await remote.write(status, over: version.etag)
        try await bucket.delete(remote.key(.status(id)))
        try await device.addNode()
        let cycle = await device.engine.cycle(.flush)
        #expect(cycle.sent == 1)
        #expect(cycle.state == .syncing)
        #expect(try await !device.store.syncState().isRetired)
        guard case .found(let next) = try await remote.status(of: id),
            case .valid(let after) = next.content
        else { throw Stopped() }
        #expect(after.retired == nil)
        // The segment went up before its status was refused, and again after it.
        #expect(after.count == 3)
    }

    /// A segment that is accepted in between begins the count anew.
    @Test func stopsAfterThreeFailuresInARow() async throws {
        let device = try await TestDevice(front, clock)
        _ = await device.engine.cycle(.now)
        for _ in 0..<7 {
            // Each needs a segment of its own.
            try await device.store.write {
                let data = DataContent.inline(Data(repeating: 9, count: 3 * 1_024 * 1_024))
                try $0.setData(data, of: try $0.createNode())
            }
        }
        let tried = Shared<[String]>([])
        front.before { request, key in
            guard request == .put, key.contains("/ops/v1/") else { return }
            let count = tried.change {
                if !$0.contains(key) { $0.append(key) }
                return $0.count
            }
            if count != 3 { throw InMemoryObjectStore.Fault(.put).error }
        }
        let cycle = await device.engine.cycle(.flush)
        #expect(tried.value.count == 6)
        #expect(cycle.sent == 1)
        #expect(cycle.error?.contains("network connection was lost") == true)
        #expect(try #require(cycle.next) - clock.now == .seconds(30))
        #expect(try await device.store.notices() == [])
        front.before(nil)
        clock.advance(by: .seconds(30))
        #expect(await device.engine.cycle().sent == 6)
    }

    /// What a stopped engine left in its cache goes, and what other programs may
    /// be writing stays.
    @Test func temporaryFiles() async throws {
        let device = try await TestDevice(front, clock)
        let blobs = device.store.blobs.root
        for name in ["segment-1", "sealed-1", "plaintext-1", "other"] {
            try Data().write(to: device.cache.appending(path: name))
        }
        // Only an engine downloads, and none runs but this one.
        let wanted = ContentHash(of: Data("wanted".utf8)), other = ContentHash(of: Data())
        try await device.store.want(wanted)
        for name in ["1", wanted.hex, other.hex, "\(other.hex)-anew"] {
            try Data().write(to: blobs.appending(path: ".tmp-download-\(name)"))
        }
        for name in [".tmp-1", "blob12.tmp", "other"] {
            for isOld in [true, false] {
                let url = blobs.appending(path: (isOld ? name : name.replacing("1", with: "9")))
                try Data().write(to: url)
                if isOld {
                    try FileManager.default.setAttributes(
                        [.modificationDate: Date(timeIntervalSinceNow: -90_000)],
                        ofItemAtPath: url.path)
                }
            }
        }
        _ = await device.engine.cycle(.now)
        let files = FileManager.default
        #expect(try files.contentsOfDirectory(atPath: device.cache.path) == ["other"])
        #expect(try Set(files.contentsOfDirectory(atPath: blobs.path))
            == [".tmp-9", "blob92.tmp", "other", ".tmp-download-\(wanted.hex)"])
    }

    /// The loop itself, on the real clock.
    @Test(.timeLimit(.forHangs)) func runsUntilItIsStopped() async throws {
        let a = try await TestDevice(front, clock), b = try await TestDevice(front, clock) {
            $0.now = { .now }
            $0.sleep = { try await Task.sleep(for: $0) }
        }
        try await a.addNode()
        _ = await a.engine.cycle(.now)
        let changes = await b.store.changes()
        let running = Task { await b.engine.run() }
        for await _ in changes where try await b.store.nodes() == a.store.nodes() { break }
        // This would wait 3 seconds, but the stop sends it.
        try await b.addNode()
        await b.engine.stop()
        await running.value
        #expect(try await b.store.unsentChanges().count == 0)

        let cancelled = Task { await a.engine.run() }
        cancelled.cancel()
        await cancelled.value
    }

    /// A second stop doesn't cut the last upload short.
    @Test(.timeLimit(.forHangs)) func stoppedTwice() async throws {
        let device = try await TestDevice(front, clock) {
            $0.now = { .now }
            $0.sleep = { try await Task.sleep(for: $0) }
        }
        try await device.addNode()
        _ = await device.engine.cycle(.now)
        try await device.addNode()
        front.before { [engine = device.engine] request, _ in
            guard request == .put else { return }
            await engine.stop()
            try Task.checkCancellation()
        }
        await device.engine.stop()
        await device.engine.run()
        #expect(try await device.store.unsentChanges().count == 0)
    }

    /// While what is left is sent, a change of the database begins no downloads.
    @Test func noDownloadsAfterAStop() async throws {
        let (_, device) = try await devicesWithFiles(3)
        await device.engine.stop()
        #expect(try await device.engine.serveWants() == nil)
        #expect(try await device.store.filesToDownload().all.files == 3)
        #expect(!front.gets.keys.contains { $0.contains("/blobs/") })
    }

    /// A bucket that never answers doesn't keep the engine from stopping, before launchd ends the
    /// service after 20 seconds.
    @Test(.timeLimit(.forHangs)) func lastUploadHasALimit() async throws {
        #expect(SyncEngine.longestLastUpload == .seconds(15))
        let device = try await TestDevice(front, clock) {
            $0.now = { .now }
            $0.sleep = { time in
                if time != SyncEngine.longestLastUpload { try await Task.sleep(for: time) }
            }
        }
        try await device.addNode()
        _ = await device.engine.cycle(.now)
        try await device.addNode()
        front.before { _, _ in try await Task.sleep(for: .seconds(3_600)) }
        await device.engine.stop()
        await device.engine.run()
        #expect(try await device.store.unsentChanges().count == 1)
    }

    private final class Kept: Sendable {}
    private struct Weak<Value: AnyObject> { weak var value: Value? }

    /// Nobody waits for the tasks that only sleep. Whoever takes the graph next relies on that it is free,
    /// also if such a task hasn't ended yet.
    @Test(.timeLimit(.forHangs)) func noTimerKeepsTheStore() async throws {
        let isOver = Shared(false), isStopping = Shared(false)
        let cycles = Shared(0), pauses = Shared(0), sleeps = Shared<[Duration]>([])
        defer { isOver.change { $0 = true } }
        // No cancellation ends it.
        let sleep = { @Sendable in
            await Task { while !isOver.value { try? await Task.sleep(for: .milliseconds(1)) } }.value
        }
        var kept: Kept? = Kept()
        let options = Weak(value: kept)
        var device: TestDevice? = try await TestDevice(front, clock) { [kept] in
            $0.didCycle = { _ in withExtendedLifetime(kept) { cycles.change { $0 += 1 } } }
            $0.sleep = { time in
                sleeps.change { $0.append(time) }
                await sleep()
            }
            $0.activityPause = {
                pauses.change { $0 += 1 }
                await sleep()
            }
        }
        kept = nil
        let store = Weak(value: device?.store)
        front.sending { key, _ in
            while key.contains("/blobs/"), !isStopping.value { try await Task.sleep(for: .milliseconds(1)) }
        }
        let content = try device!.store.content(Data(repeating: 1, count: 5_000))
        try await device!.store.write { try $0.setData(content, of: $0.createNode()) }
        let run = Task { [engine = device!.engine] in await engine.run() }
        try await eventually { pauses.value > 0 && cycles.value > 0 && !sleeps.value.isEmpty }
        isStopping.change { $0 = true }
        await device!.engine.stop()
        await run.value
        #expect(sleeps.value.contains(SyncEngine.longestLastUpload))
        device = nil
        try await eventually { options.value == nil && store.value == nil }
    }

    /// An engine that hangs without an error doesn't keep a command waiting.
    @Test(.timeLimit(.forHangs)) func waitWithoutAProblem() async throws {
        let device = try await TestDevice(front, clock)
        // It holds the lock of an engine.
        defer { withExtendedLifetime(device) {} }
        let wait = try await LogStore.waitForEngine(of: device.store, patience: .milliseconds(50)) {
            (EngineProgress<Void>.waiting(problem: nil), left: 1)
        }
        guard case .tooLong(let problem) = wait else { throw CancellationError() }
        #expect(problem.contains("doesn't say"))
    }

    /// An engine that finds nothing new, again and again, doesn't get on with anything.
    @Test(.timeLimit(.forHangs)) func looksDontKeepACommandWaiting() async throws {
        let device = try await TestDevice(front, clock)
        defer { withExtendedLifetime(device) {} }
        let other = try LogStore(at: device.store.directory, options: .test())
        let looks = Task {
            for look in 1... {
                try await other.recordLook(began: Int64(look))
                try await Task.sleep(for: .milliseconds(20))
            }
        }
        defer { looks.cancel() }
        let wait = try await LogStore.waitForEngine(of: device.store, patience: .seconds(1)) {
            (EngineProgress<Void>.waiting(problem: "refused"), left: 1)
        }
        guard case .tooLong("refused") = wait else { throw CancellationError() }
    }

    /// Any other change of the database is progress, also if the caller sees no difference.
    @Test(.timeLimit(.forHangs)) func changesKeepACommandWaiting() async throws {
        let device = try await TestDevice(front, clock)
        defer { withExtendedLifetime(device) {} }
        let patience = Duration.seconds(1)
        var (first, last): (ContinuousClock.Instant?, ContinuousClock.Instant?)
        var change: Task<Void, any Error>?
        let wait = try await LogStore.waitForEngine(of: device.store, patience: patience) {
            let now = ContinuousClock.now
            // Before the alarm can go off, only a change makes it look.
            if let first, now - first < patience { last = now }
            if first == nil {
                first = now
                change = Task {
                    try await Task.sleep(for: patience / 2)
                    try await device.addNode()
                }
            }
            return (EngineProgress<Void>.waiting(problem: "offline"), left: 1)
        }
        guard case .tooLong = wait else { throw CancellationError() }
        // Under heavy load the change can come too late. Then this tests nothing.
        if let last { #expect(ContinuousClock.now - last >= patience) }
        try await change?.value
    }

    /// Nothing tells the wait of a change here. It finds what the engine has done before
    /// it gives up, goes on as long as each look finds something new, and otherwise says
    /// what the last one found.
    @Test(.timeLimit(.forHangs)) func looksBeforeItGivesUp() async throws {
        typealias Look = (EngineProgress<String>, left: Int)
        let device = try await TestDevice(front, clock)
        defer { withExtendedLifetime(device) {} }
        func wait(for looks: [Look]) async throws -> (String, looks: Int) {
            var count = 0
            let wait = try await LogStore.waitForEngine(
                of: device.store, patience: .milliseconds(1)
            ) {
                count += 1
                return looks[min(count, looks.count) - 1]
            }
            return switch wait {
            case .ended(let result): (result, count)
            case .tooLong(let problem): (problem, count)
            case .noEngine: ("no engine", count)
            }
        }
        #expect(
            try await wait(for: [(.waiting(problem: "offline"), 1), (.ended("done"), 0)])
                == ("done", 2))
        #expect(
            try await wait(for: [
                (.waiting(problem: "offline"), 2), (.waiting(problem: "offline"), 1),
                (.waiting(problem: nil), 1), (.waiting(problem: "refused"), 1),
            ]) == ("refused", 5))
    }

    /// Another program answers right after the first look. A wait that began to listen only then
    /// would never hear of it.
    @Test(.timeLimit(.forHangs)) func hearsOfAnAnswerRightAfterItsLook() async throws {
        let device = try await TestDevice(front, clock)
        defer { withExtendedLifetime(device) {} }
        let other = try LogStore(at: device.store.directory, options: .test())
        var looks = 0
        let wait = try await LogStore.waitForEngine(of: device.store, patience: .seconds(3_600)) {
            looks += 1
            if looks > 1 { return (.ended("done"), left: 0) }
            try await other.requestRepair()
            return (.waiting(problem: nil), left: 0)
        }
        guard case .ended("done") = wait else {
            Issue.record("\(wait)")
            return
        }
    }

    /// A repair that gets on is no reason to give up, although the caller sees no
    /// difference.
    @Test(.timeLimit(.forHangs)) func seesThatARepairGetsOn() async throws {
        let device = try await TestDevice(front, clock)
        defer { withExtendedLifetime(device) {} }
        try await device.addNode()
        try await device.store.requestRepair()
        var looks = 0
        let wait = try await LogStore.waitForEngine(
            of: device.store, patience: .milliseconds(1)
        ) {
            looks += 1
            if looks == 2 { try await device.store.markSentSilently() }
            return (looks < 3 ? .waiting(problem: "offline") : .ended("done"), left: 0)
        }
        guard case .ended("done") = wait else {
            Issue.record("\(wait)")
            return
        }
    }

    /// An alarm that goes off during a long look doesn't end the wait right after it.
    @Test(.timeLimit(.forHangs)) func waitsAfterALongLook() async throws {
        let device = try await TestDevice(front, clock)
        defer { withExtendedLifetime(device) {} }
        let patience = Duration.milliseconds(300)
        var looks = 0
        var end = ContinuousClock.now
        let wait = try await LogStore.waitForEngine(of: device.store, patience: patience) {
            looks += 1
            // The news makes the second look begin before the alarm, except under heavy load.
            // Then this tests nothing, and passes.
            if looks == 1 { await device.store.announceChange() }
            if looks == 2 {
                try await Task.sleep(for: patience * 2)
                end = .now
            }
            return (EngineProgress<Void>.waiting(problem: "offline"), left: looks < 2 ? 1 : 0)
        }
        guard case .tooLong = wait else { throw CancellationError() }
        #expect(ContinuousClock.now - end >= patience)
    }

    /// What an engine did last counts also if it is gone when the wait hears of it.
    @Test(.timeLimit(.forHangs)) func looksOnceTheEngineIsGone() async throws {
        let store = try UploaderTests().makeStore()
        var looks = 0
        let wait = try await LogStore.waitForEngine(of: store, patience: .seconds(3_600)) {
            looks += 1
            return (looks == 1 ? .waiting(problem: nil) : .ended("done"), left: 0)
        }
        guard case .ended("done") = wait else {
            Issue.record("\(wait)")
            return
        }
    }

    /// A flush sends at once, although a discovery is waiting for the bucket.
    @Test(.timeLimit(.forHangs)) func flushDuringADiscovery() async throws {
        let a = try await TestDevice(bucket, clock), b = try await TestDevice(front, clock) {
            $0.now = { .now }
            $0.sleep = { try await Task.sleep(for: $0) }
        }
        try await a.addNode()
        _ = await a.engine.cycle(.now)
        try await b.addNode()
        let (waiting, signal) = AsyncStream.makeStream(of: Void.self)
        front.before { request, key in
            guard request == .get, key.contains("/ops/v1/") else { return }
            signal.yield()
            try await Task.sleep(for: .seconds(3_600))
        }
        let changes = await b.store.changes()
        let running = Task { await b.engine.run() }
        for await _ in waiting { break }
        await b.engine.wake(.flush)
        for await _ in changes where try await b.store.unsentChanges().count == 0 { break }
        #expect(try await b.store.unsentChanges().count == 0)
        running.cancel()
        await running.value
    }

    // MARK: Interruptions

    /// The engine is stopped after every single request and transaction, also
    /// between a request and its answer, and another one goes on.
    @Test func stopsAnywhere() async throws {
        var step = 0
        var isDone = false
        while !isDone {
            let test = SyncEngineTests()
            let (front, bucket, clock) = (test.front, test.bucket, test.clock)
            let a = try await TestDevice(front, clock), b = try await TestDevice(front, clock)
            for device in [a, b, a] {
                try await device.addNode()
                _ = await device.engine.cycle(.now)
            }
            let blob = try a.store.content(Data(repeating: 1, count: 3_000))
            try await a.store.write { try $0.setData(blob, of: try $0.createNode()) }
            for _ in 0..<2 { try await b.addNode() }
            _ = await b.engine.cycle(.now)
            clock.advance(by: .seconds(86_400))

            let events = Shared(0)
            let last = step
            let event: @Sendable () throws -> Void = {
                if events.change({ $0 += 1; return $0 }) > last { throw Stopped() }
            }
            front.before { _, _ in try event() }
            front.after { _, _ in try event() }
            a.didCommit.change { $0 = event }
            _ = try? await a.engine.completeCycle()
            isDone = events.value <= step
            front.before(nil)
            front.after(nil)
            let unsent = try await a.store.unsentChanges().count
            #expect(unsent == (isDone ? 0 : unsent))

            let again = try await TestDevice(front, clock, at: try a.copy())
            #expect(try await again.engine.completeCycle().error == nil)
            #expect(try await again.store.unsentChanges().count == 0)
            #expect(await b.engine.cycle(.now).error == nil)
            #expect(try await again.store.contents() == b.store.contents())
            #expect(try await again.store.notices() == [])
            #expect(try await b.store.nodes().count == 7)
            #expect(await bucket.object(directory) != nil)
            step += 1
        }
        #expect(step > 40)
    }

    /// A disk that goes back to an earlier state gets back what it had sent, and
    /// what it does then is sent too.
    @Test func restoredDatabase() async throws {
        let a = try await TestDevice(front, clock), b = try await TestDevice(front, clock)
        try await a.addNode()
        _ = await a.engine.cycle(.now)
        let old = try a.copy()
        for _ in 0..<3 {
            try await a.addNode()
            _ = await a.engine.cycle(.now)
        }
        let restored = try await TestDevice(front, clock, at: old)
        try await restored.addNode()
        for device in [restored, b, restored] {
            #expect(await device.engine.cycle(.now).error == nil)
        }
        #expect(try await restored.store.nodes().count == 6)
        #expect(try await b.store.contents() == restored.store.contents())
        #expect(try await restored.store.notices() == [])
    }

    /// Two copies go on at once under one id. Both make the same edit at the same time, both
    /// send what neither had sent, and one writes their status while the other is about to.
    @Test func copiesThatGoOn() async throws {
        let a = try await TestDevice(front, clock), b = try await TestDevice(front, clock)
        try await a.addNode()
        for device in [a, b] { _ = await device.engine.cycle(.now) }
        try await a.addNode()
        let copy = try await TestDevice(
            front, clock, at: try a.copy(), change: { $0.deviceName = { "Copy" } })
        let edge = LogEdge(
            source: .origin, label: NodeID("000000000001")!, sink: NodeID("000000000002")!)
        for device in [a, copy] { try await device.store.write { try $0.insertEdge(edge) } }
        let edits = try await a.store.unsentIDs().union(copy.store.unsentIDs())
        #expect(edits.count == 3)
        // It can't take away what the other one added.
        try await a.store.write { _ = try $0.removeEdge(edge) }

        let id = try await a.store.deviceID()
        let status = "\(testGraph.hex)/devices/v1/\(id.hex)"
        let isFirst = Shared(true)
        front.before { request, key in
            guard request == .put, key == status,
                isFirst.change({ let was = $0; $0 = false; return was })
            else { return }
            #expect(await copy.engine.cycle(.now).error == nil)
        }
        #expect(await a.engine.cycle(.now).error == nil)
        #expect(!isFirst.value)
        front.before(nil)

        /// The name that the other device shows for both, after this one has written.
        func name(after device: TestDevice) async throws -> String? {
            try await device.addNode()
            for device in [device, b] { #expect(await device.engine.cycle(.now).error == nil) }
            return try await b.store.devices().first { $0.device == id }?.name
        }
        #expect(try await name(after: copy) == "Copy")
        #expect(try await name(after: a) == "Mac")
        for device in [copy, a, b] { #expect(await device.engine.cycle(.now).error == nil) }
        for device in [a, copy, b] {
            #expect(try await device.store.changeIDs().isSuperset(of: edits))
            #expect(try await device.store.contents() == a.store.contents())
            #expect(try await device.store.edges().contains(edge))
            #expect(try await device.store.unsentIDs() == [])
            #expect(try await device.store.notices() == [])
        }
        #expect(try await b.store.devices().count == 2)
    }

    // MARK: Many devices, at random

    static let seeds = ProcessInfo.processInfo.environment["SYNC_SEEDS"].flatMap { Int($0) } ?? 40

    /// Edits, cycles, failures of every kind, stops, copies and restored
    /// databases, in any order. In the end every device has the same tables and
    /// has sent everything. A change that waited for its file when its disk went
    /// back is lost, and if a later one was sent, every device says so.
    @Test(arguments: 0..<seeds) func anyOrder(seed: Int) async throws {
        var random = SplitMix(state: UInt64(seed) &* 0x9e37_79b9 &+ 1)
        func chance(_ percent: Int) -> Bool { Int.random(in: 0..<100, using: &random) < percent }
        let faults = Shared((percent: 0, random: SplitMix(state: UInt64(seed) &+ 77)))
        let hook: HookedStore.Hook = { _, _ in
            let failure = faults.change { faults -> Int? in
                guard Int.random(in: 0..<100, using: &faults.random) < faults.percent else {
                    return nil
                }
                return Int.random(in: 0..<3, using: &faults.random)
            }
            switch failure {
            case nil: break
            case 0: throw InMemoryObjectStore.Fault(.get).error
            case 1:
                throw ObjectStoreError.http(
                    status: 503, code: "SlowDown", message: nil, request: "test")
            default:
                throw ObjectStoreError.http(
                    status: 403, code: "AccessDenied", message: nil, request: "test")
            }
        }
        front.before(hook)
        front.after(hook)
        let fetches = chance(50) ? 1 : 8
        var devices: [TestDevice] = []
        for _ in 0..<3 { devices.append(try await TestDevice(front, clock, fetches: fetches)) }
        var old: [URL] = []
        var lost: Set<Data> = []
        for _ in 0..<50 {
            let index = Int.random(in: 0..<devices.count, using: &random)
            let device = devices[index]
            switch Int.random(in: 0..<100, using: &random) {
            case ..<45: try await edit(device.store, &random)
            case ..<80:
                faults.change { [percent = chance(50) ? 0 : 15] in $0.percent = percent }
                if chance(20) {
                    // The program is stopped after a transaction.
                    let left = Shared(Int.random(in: 0..<12, using: &random))
                    device.didCommit.change {
                        $0 = { if left.change({ $0 -= 1; return $0 }) < 0 { throw Stopped() } }
                    }
                    _ = await device.engine.cycle(.now)
                    devices[index] = try await TestDevice(
                        front, clock, at: try device.copy(), fetches: fetches)
                } else {
                    let occasions: [SyncEngine.Occasion] = [.now, .due, .flush]
                    _ = await device.engine.cycle(occasions.randomElement(using: &random)!)
                    if chance(50) { _ = try await device.engine.serveFiles() }
                }
                faults.change { $0.percent = 0 }
            case ..<90:
                clock.advance(by: .seconds([1, 5, 40, 86_400].randomElement(using: &random)!))
            case ..<93: old.append(try device.copy())
            case ..<96:
                guard !old.isEmpty else { break }
                // A disk goes back, perhaps to that of another device, whose id
                // two databases then share.
                lost.formUnion(try await device.store.unsentIDs())
                devices[index] = try await TestDevice(
                    front, clock, at: old.removeFirst(), fetches: fetches)
            default:
                guard devices.count < 5 else { break }
                devices.append(try await TestDevice(
                    front, clock, at: try device.copy(), fetches: fetches))
            }
        }
        var written: Set<Data> = []
        for device in devices { written.formUnion(try await device.store.changeIDs()) }
        for _ in 0..<3 {
            for device in devices {
                let cycle = try await device.engine.completeCycle()
                #expect(cycle.error == nil)
            }
            // The complete listing finds what no status announces.
            clock.advance(by: .seconds(86_400))
        }
        let contents = try await devices[0].store.contents()
        for device in devices {
            #expect(try await device.store.contents() == contents)
            #expect(try await device.store.unsentChanges().count == 0)
            #expect(try await device.store.changeIDs().isSuperset(of: written))
            let lasting = try await device.store.notices()
            let missing = try await device.store.missingIDs()
            #expect(missing.isSubset(of: lost.subtracting(written)))
            #expect(lasting.count == (missing.isEmpty ? 0 : 1))
            #expect(lasting.allSatisfy { $0.contains("(changes-missing)") })
        }
    }

    func edit(_ store: LogStore, _ random: inout SplitMix) async throws {
        let nodes = try await store.nodes().sorted { $0.text < $1.text }
        let some = (0..<3).map { _ in nodes.randomElement(using: &random)! }
        let kind = Int.random(in: 0..<6, using: &random)
        let data = Data((0..<(kind == 3 ? 2_000 : 20)).map { _ in
            UInt8.random(in: 0...255, using: &random)
        })
        let content = try store.content(data)
        try await store.write { change in
            switch kind {
            case 0, 1: _ = try change.createNode()
            case 2: try change.insertEdge(LogEdge(source: some[0], label: some[1], sink: some[2]))
            case 3, 4: try change.setData(content, of: some[0])
            default:
                if some[0] != .origin {
                    try change.deleteNode(some[0])
                } else {
                    _ = try change.createNode()
                }
            }
        }
    }
}

struct SplitMix: RandomNumberGenerator, Sendable {
    var state: UInt64
    mutating func next() -> UInt64 {
        state &+= 0x9e37_79b9_7f4a_7c15
        var z = state
        z = (z ^ (z >> 30)) &* 0xbf58_476d_1ce4_e5b9
        z = (z ^ (z >> 27)) &* 0x94d0_49bb_1331_11eb
        return z ^ (z >> 31)
    }
}

extension InMemoryObjectStore {
    func objects() -> [String: Data] {
        Dictionary(uniqueKeysWithValues: keys.map { ($0, object($0)!) })
    }
}

/// Without keys.
private actor CountingKeyStore: GraphKeyStore {
    private(set) var looks = 0

    func items(of graph: GraphID) -> [KeyID: Data] {
        looks += 1
        return [:]
    }

    func add(_ keys: GraphKeys) {}
}
