import Foundation
import GraphEncryption
import GraphLog
import GraphStore
import Testing
@testable import GraphLogStore
@testable import GraphSync

/// Runs a hook before and after each use of a key store.
struct HookedKeyStore: GraphKeyStore {
    let keys: InMemoryGraphKeyStore
    var hook: @Sendable () async throws -> Void

    func items(of graph: GraphID) async throws -> [KeyID: Data] {
        try await hook()
        let items = await keys.items(of: graph)
        try await hook()
        return items
    }

    func add(_ new: GraphKeys) async throws {
        try await hook()
        await keys.add(new)
        try await hook()
    }
}

extension LogStore {
    /// Every row that says how the graph syncs.
    func settings() throws -> [String] {
        try ["meta", "sync_state", "device"].flatMap { table in
            try db.rows("SELECT * FROM \(table)").map { "\(table) \($0.values)" }
        }
    }

    /// A merge into another copy of the graph, without its checks.
    func enter(_ remote: SyncRemote, key: KeyID) async throws {
        let state = try syncState()
        try await go(to: remote, of: state.graph, key: key, from: state.place, as: state.device)
    }
}

/// Switching a local graph to synced, and the first-sync check
/// (docs/storage-sync/encryption.md, Keys when a graph is first synced,
/// joined or merged).
@Suite(.removingGraphs) struct FirstSyncTests {
    let bucket = InMemoryObjectStore(pageSize: 3)
    let front: HookedStore
    let clock = TimeBox()

    init() { front = HookedStore(bucket) }

    var root: String { testGraph.hex + "/" }
    var directory: String { root + "devices/v1/directory" }

    // MARK: Helpers

    /// A local graph with two changes, one with a file.
    func local() async throws -> URL {
        let store = try LogStore.create(
            at: temporaryGraphDirectory(), graph: testGraph,
            options: .test(now: { [clock] in clock.wall }))
        try await store.write { _ = try $0.createNode() }
        let file = try store.content(Data(repeating: 1, count: 3_000))
        try await store.write { try $0.setData(file, of: try $0.createNode()) }
        return store.directory
    }

    func device(
        _ directory: URL, _ keys: any GraphKeyStore, _ remote: SyncRemote = testRemote
    ) async throws -> TestDevice {
        try await TestDevice(front, clock, at: directory, remote: remote, keys: keys)
    }

    func setup(_ keys: any GraphKeyStore, _ remote: SyncRemote = testRemote) -> SyncSetup {
        SyncSetup(remote: remote, keys: keys, retries: testOptions(clock).retries)
    }

    /// A new device that has read everything.
    func joined(_ keys: any GraphKeyStore) async throws -> TestDevice {
        let store = try await setup(keys).join(
            testGraph, at: temporaryGraphDirectory(), in: front,
            options: .test(now: { [clock] in clock.wall }))
        let device = try await device(store.directory, keys)
        #expect(try await device.engine.completeCycle().error == nil)
        #expect(try await device.store.maintenance() == nil)
        return device
    }

    /// The keys that seal what is in the bucket.
    func keyIDs() async throws -> Set<KeyID> {
        var ids: Set<KeyID> = []
        for (key, data) in await bucket.objects() {
            let name = try #require(ObjectName(path: String(key.dropFirst(root.count))))
            ids.insert(try EnvelopeHeader(of: data, expecting: name.kind).keyID)
        }
        return ids
    }

    /// Cycles of all, with a complete listing of each, until they are equal and
    /// everything is sent.
    func expectEqual(
        _ devices: [TestDevice], _ location: SourceLocation = #_sourceLocation
    ) async throws {
        for _ in 0..<3 {
            clock.advance(by: .seconds(86_400))
            for device in devices {
                #expect(
                    try await device.engine.completeCycle().error == nil, sourceLocation: location)
            }
        }
        let contents = try await devices[0].store.contents()
        for device in devices {
            #expect(try await device.store.contents() == contents, sourceLocation: location)
            #expect(try await device.store.unsentIDs() == [], sourceLocation: location)
            #expect(try await device.store.notices() == [], sourceLocation: location)
            #expect(try await device.store.maintenance() == nil, sourceLocation: location)
        }
    }

    /// The engine has stopped, has sent nothing, and an engine that starts again
    /// stops too.
    func expectStopped(
        _ device: TestDevice, _ keys: any GraphKeyStore, _ code: String = "graph-already-exists",
        _ location: SourceLocation = #_sourceLocation
    ) async throws {
        let all = try await device.store.changeIDs()
        let objects = await bucket.objects()
        for device in [device, try await self.device(try device.copy(), keys)] {
            for occasion in [SyncEngine.Occasion.now, .flush, .due] {
                let cycle = try await device.engine.completeCycle(occasion)
                #expect(cycle.state == .firstSyncPending, sourceLocation: location)
                if occasion != .due { continue }
                #expect(cycle.error?.contains(code) == true, sourceLocation: location)
                #expect(cycle.next == nil, sourceLocation: location)
                #expect(try await device.store.syncText("last_error") == cycle.error)
            }
            #expect(try await device.engine.serveWants() == nil)
            #expect(try await device.store.syncState().isFirstSyncPending)
            #expect(try await device.store.unsentIDs() == all, sourceLocation: location)
        }
        #expect(await bucket.objects() == objects, sourceLocation: location)
        // The user goes on editing.
        try await device.addNode()
        #expect(try await device.store.unsentIDs().count == all.count + 1)
    }

    // MARK: Adding

    @Test func sendsEverything() async throws {
        let keys = InMemoryGraphKeyStore()
        let a = try await device(try await local(), keys)
        let old = try await a.store.deviceID()
        let changes = try await a.store.changeIDs()
        let commits = Shared(0)
        a.didCommit.change { $0 = { commits.change { $0 += 1 } } }
        #expect(try await setup(keys).add(a.store, to: front) == .switched(couldNotLook: nil))
        #expect(commits.value == 1)
        let state = try await a.store.syncState()
        #expect(state.mode == .synced)
        #expect(state.isFirstSyncPending)
        #expect(state.repair == .reading)
        #expect(state.remote == testRemote)
        #expect(state.device != old)
        #expect(await keys.items(of: testGraph).keys.map(\.self) == [try #require(state.key)])
        #expect(!state.maySync && !state.mayUpload)
        #expect(await bucket.keys == [])
        #expect(await bucket.requestCounts == [.list: 1])

        // Another program adds it once more.
        let settings = try await a.store.settings()
        #expect(try await setup(keys, otherRemote).add(a.store, to: front) == .alreadySynced)
        // Even if both looked before one of them switched it.
        #expect(try await !a.store.switchToSynced(with: otherRemote, key: testKeys().id))
        #expect(try await a.store.settings() == settings)
        #expect(await bucket.requestCounts == [.list: 1])

        // The changes of the old id go like the others.
        try await a.addNode()
        let cycle = try await a.engine.completeCycle()
        #expect(cycle.error == nil)
        let report = try #require(try await a.store.repairReport())
        #expect(report.finished != nil)
        #expect(report.changes == 3)
        #expect(report.files == 1)
        #expect(try await !a.store.syncState().isFirstSyncPending)
        #expect(try await a.store.changeIDs().isSuperset(of: changes))
        let b = try await joined(keys)
        #expect(try await b.store.devices().map(\.device).contains(old) == false)
        try await expectEqual([a, b])
        #expect(try await keyIDs() == [try #require(state.key)])
    }

    /// The step asks for the repair by itself. Requests of a client at any moment
    /// after it make the repair begin again, and nothing else.
    @Test func requestDuringTheFirstSync() async throws {
        var step = 0
        var isDone = false
        while !isDone {
            let test = FirstSyncTests()
            let keys = InMemoryGraphKeyStore(testKeys())
            let a = try await test.device(try await test.local(), keys)
            _ = try await test.setup(keys).add(a.store, to: test.front)
            let events = Shared(0)
            let store = a.store
            test.front.after { [step] _, _ in
                if events.change({ $0 += 1; return $0 }) == step + 1 {
                    try await store.requestRepair()
                }
            }
            for _ in 0..<3 {
                #expect(try await a.engine.completeCycle().error == nil)
                test.clock.advance(by: .seconds(40))
            }
            test.front.after(nil)
            isDone = events.value <= step
            // The request can have come in the last of them.
            #expect(try await a.engine.completeCycle().error == nil)
            #expect(try await store.syncState().repair == nil)
            #expect(try await store.repairReport()?.finished != nil)
            try await test.expectEqual([a, try await test.joined(keys)])
            step += 1
        }
        #expect(step > 8)
    }

    /// The graph moves before the engine has looked at the place. The old one isn't taken.
    @Test func entryChangedBeforeTheCheck() async throws {
        let keys = InMemoryGraphKeyStore(testKeys())
        let a = try await TestDevice(front, clock, at: try await local(), keys: keys)
        // Without a look, so that no request is made.
        _ = try await setup(keys).add(a.store, to: nil)
        try await a.store.move(to: otherRemote)
        #expect(try await a.engine.completeCycle().state == .remoteChanged)
        #expect(await bucket.requestCounts == [:])
        let other = InMemoryObjectStore()
        let moved = try await TestDevice(
            other, clock, at: try a.copy(), remote: otherRemote, keys: keys)
        #expect(try await moved.engine.completeCycle().error == nil)
        #expect(try await !moved.store.syncState().isFirstSyncPending)
        #expect(try await moved.store.repairReport()?.changes == 2)
        #expect(await bucket.keys == [])
    }

    /// What a graph remembers of an earlier bucket goes.
    @Test func forgetsAnEarlierBucket() async throws {
        let keys = InMemoryGraphKeyStore(testKeys())
        let first = try await device(try await local(), keys)
        _ = try await setup(keys).add(first.store, to: front)
        _ = try await first.engine.completeCycle()
        try await first.store.run("UPDATE meta SET value = 'local' WHERE key = 'mode'")
        for key in await bucket.keys { try await bucket.delete(key) }
        let again = try await device(try first.copy(), keys)
        _ = try await setup(keys).add(again.store, to: front)
        #expect(try await again.store.unsentIDs() == again.store.changeIDs())
        #expect(try await again.store.count("segment") == 0)
        #expect(try await again.store.count("device") == 0)
        _ = try await again.engine.completeCycle()
        try await expectEqual([again, try await joined(keys)])
    }

    /// The step is on stable storage before anything relies on it, and so is the
    /// end of the check.
    @Test func isFlushed() async throws {
        let keys = InMemoryGraphKeyStore()
        let a = try await device(try await local(), keys)
        func isFlushed() async throws -> Bool {
            try await a.store.count("pragma_fullfsync WHERE fullfsync = 1") == 1
        }
        _ = await a.engine.cycle()
        #expect(try await !isFlushed())
        _ = try await setup(keys).add(a.store, to: front)
        #expect(try await isFlushed())
        _ = await a.engine.cycle()
        #expect(try await !isFlushed())
        try await a.store.endFirstSync()
        #expect(try await isFlushed())
    }

    /// Nothing changes, neither here nor in the key store nor in the bucket.
    @Test func refusals() async throws {
        let other = GraphKeys(graph: testGraph, key: try .random())
        let damaged = InMemoryGraphKeyStore()
        await damaged.set(other.key.bytes, graph: testGraph, id: testKeys().id)
        struct Full: Error, CustomStringConvertible { var description: String { "no room (test)" } }
        let isFull = HookedKeyStore(keys: InMemoryGraphKeyStore()) { throw Full() }
        let uses = Shared(0)
        let refusesNew = HookedKeyStore(keys: InMemoryGraphKeyStore()) {
            if uses.change({ $0 += 1; return $0 }) > 2 { throw Full() }
        }
        for (keys, planted, code) in [
            (damaged, nil, "invalid-key-item"),
            (isFull, nil, "no room"),
            (refusesNew, nil, "key-not-stored"),
            (InMemoryGraphKeyStore(), "devices/v1/directory", "ge sync join --merge"),
            (InMemoryGraphKeyStore(), "devices/v1/directory", "graph-already-exists"),
            (InMemoryGraphKeyStore(), "zzz", "no graph that can be joined"),
            (InMemoryGraphKeyStore(), "blobs/v1/x", "graph-already-exists"),
        ] as [(any GraphKeyStore, String?, String)] {
            if let planted { try await bucket.put(root + planted, .data(Data([1]))) }
            let objects = await bucket.objects()
            let a = try await device(try await local(), keys)
            let settings = try await a.store.settings()
            let memory = keys as? InMemoryGraphKeyStore
            let items = await memory?.items(of: testGraph)
            await #expect { try await setup(keys).add(a.store, to: front) } throws: {
                "\($0)".contains(code)
            }
            #expect(try await a.store.settings() == settings)
            #expect(await bucket.objects() == objects)
            // No key was made, also not beside a damaged one.
            #expect(await memory?.items(of: testGraph) == items)
            if let planted { try await bucket.delete(root + planted) }
        }
        let a = try await device(try await local(), InMemoryGraphKeyStore())
        try await a.store.run("INSERT INTO meta VALUES ('maintenance', 'migrating')")
        let keys = InMemoryGraphKeyStore()
        await #expect(throws: GraphStoreError.inMaintenance(.migrating)) {
            try await setup(keys).add(a.store, to: front)
        }
        #expect(await keys.items(of: testGraph) == [:])
    }

    /// One good item is used, whatever else is there.
    @Test func reusesTheKey() async throws {
        let keys = InMemoryGraphKeyStore(testKeys())
        let other = GraphKeys(graph: testGraph, key: try .random())
        await keys.set(Data([1]), graph: testGraph, id: other.id)
        let a = try await device(try await local(), keys)
        _ = try await setup(keys).add(a.store, to: front)
        #expect(try await a.store.syncState().key == testKeys().id)
        #expect(await keys.items(of: testGraph).count == 2)
    }

    /// Two copies stored a key each and stopped before their local step. Then
    /// iCloud Keychain brings both keys to both, and both take the same.
    @Test func severalUnusedKeys() async throws {
        let original = try await device(try await local(), InMemoryGraphKeyStore())
        let shared = InMemoryGraphKeyStore()
        var copies: [TestDevice] = []
        for _ in 0..<2 {
            let own = InMemoryGraphKeyStore()
            let copy = try await device(try original.copy(), own)
            try await copy.store.run(
                """
                CREATE TRIGGER stop BEFORE INSERT ON sync_state
                BEGIN SELECT RAISE(ABORT, 'stopped (test)'); END
                """)
            await #expect(throws: (any Error).self) {
                try await setup(own).add(copy.store, to: front)
            }
            try await copy.store.run("DROP TRIGGER stop")
            #expect(try await copy.store.mode() == .local)
            for (id, item) in await own.items(of: testGraph) {
                await shared.set(item, graph: testGraph, id: id)
            }
            copies.append(try await device(try copy.copy(), shared))
        }
        // A third key makes it unlikely that any order gives the smallest.
        await shared.add(testKeys())
        let ids = await shared.items(of: testGraph).keys.sorted()
        #expect(ids.count == 3)
        for copy in copies {
            #expect(try await setup(shared).add(copy.store, to: front) == .switched(couldNotLook: nil))
            #expect(try await copy.store.syncState().key == ids[0])
        }
        #expect(await shared.items(of: testGraph).count == 3)
        #expect(try await copies[0].engine.completeCycle().error == nil)
        #expect(try await keyIDs() == [ids[0]])
        _ = await copies[1].engine.cycle(.now)
        try await expectStopped(copies[1], shared)
        try await expectEqual([copies[0], try await joined(shared)])
    }

    /// The other of two keys was used in the bucket. The check stops the graph.
    @Test func otherKeyWasUsed() async throws {
        let keys = InMemoryGraphKeyStore(testKeys(), GraphKeys(graph: testGraph, key: try .random()))
        let ids = await keys.items(of: testGraph).keys.sorted()
        let used = GraphKeys(
            graph: testGraph, key: GraphKey(bytes: await keys.items(of: testGraph)[ids[1]]!)!)
        let theirs = DeviceDirectory(graph: testGraph, devices: [testDevice(1)])
        try await bucket.put(directory, .data(try used.seal(theirs.encoded(), as: .directory)))
        let a = try await device(try await local(), keys)
        _ = try await setup(keys).add(a.store, to: nil)
        #expect(await a.engine.cycle(.now).error?.contains(ids[1].hex) == true)
        try await expectStopped(a, keys)
    }

    /// The key is written nowhere but into its store.
    @Test func keyStaysSecret() async throws {
        let keys = InMemoryGraphKeyStore()
        let a = try await device(try await local(), keys)
        _ = try await setup(keys).add(a.store, to: front)
        _ = try await a.engine.completeCycle()
        let key = try #require(await keys.items(of: testGraph).values.first)
        var written = Array(await bucket.objects().values)
        // Of a copy: only SQLite may open the files of an open database.
        let copy = try a.copy()
        for name in ["graph.sqlite3", "graph.sqlite3-wal"] {
            written.append(try Data(contentsOf: copy.appending(path: name)))
        }
        let hex = key.map { String(format: "%02x", $0) }.joined()
        let forms = [
            key, Data(hex.utf8), Data(key.base64EncodedString().utf8),
            Data(GraphKey(bytes: key)!.code.utf8),
        ]
        for data in written {
            for form in forms { #expect(data.range(of: form) == nil) }
        }
    }

    /// Every write of every kind: of an object that is there already, of one that was lost, and of
    /// a change so large that it goes through a file.
    @Test func everyWriteIsSealedWithASaltOfItsOwn() async throws {
        let writes = Shared<[(key: String, data: Data)]>([])
        front.after { [bucket] request, key in
            guard request == .put, let data = await bucket.object(key) else { return }
            writes.change { $0.append((key, data)) }
        }
        let keys = InMemoryGraphKeyStore()
        let a = try await device(try await local(), keys)
        _ = try await setup(keys).add(a.store, to: front)
        #expect(try await a.engine.completeCycle().error == nil)
        let b = try await joined(keys)
        try await b.store.write { change in
            for _ in 0..<3 {
                let data = DataContent.inline(Data(repeating: 9, count: 2 * 1_024 * 1_024))
                try change.setData(data, of: try change.createNode())
            }
        }
        try await expectEqual([a, b])
        let blob = try #require(await bucket.keys.first { $0.contains("/blobs/") })
        try await bucket.delete(blob)
        try await a.store.requestRepair()
        #expect(try await a.engine.completeCycle().error == nil)

        let item = try #require(await keys.items(of: testGraph).values.first)
        let graph = GraphKeys(graph: testGraph, key: try #require(GraphKey(bytes: item)))
        var kinds: Set<ObjectKind> = [], salts: Set<Data> = []
        for (key, data) in writes.value {
            let name = try #require(ObjectName(path: String(key.dropFirst(root.count))))
            #expect(throws: Never.self, "\(key)") { try graph.open(data, as: name) }
            kinds.insert(name.kind)
            salts.insert(data[21..<53])
        }
        #expect(kinds == Set(ObjectKind.allCases))
        #expect(salts.count == writes.value.count)
        #expect(writes.value.count { $0.key == blob } == 2)
        #expect(writes.value.count { $0.data.count > 6 * 1_024 * 1_024 } == 1)
    }

    @Test func eachGraphHasAKeyOfItsOwn() async throws {
        let keys = InMemoryGraphKeyStore()
        var secrets: Set<Data> = []
        for graph in [testGraph, targetGraph] {
            let store = try LogStore.create(
                at: temporaryGraphDirectory(), graph: graph, options: .test())
            _ = try await setup(keys).add(store, to: front)
            secrets.formUnion(await keys.items(of: graph).values)
        }
        #expect(secrets.count == 2)
    }

    // MARK: The check

    /// The answer to the create is lost, and perhaps the looks after it fail too.
    /// Another device joins before the first one looks again, or doesn't.
    @Test(arguments: [false, true], [false, true])
    func lostAnswer(looksFail: Bool, isJoined: Bool) async throws {
        let keys = InMemoryGraphKeyStore()
        let a = try await device(try await local(), keys)
        _ = try await setup(keys).add(a.store, to: front)
        let error = InMemoryObjectStore.Fault(.put).error
        front.after { [front, directory] request, key in
            guard request == .put, key == directory else { return }
            if looksFail { front.before { _, _ in throw error } }
            throw error
        }
        var devices = [a]
        if !looksFail {
            if isJoined {
                front.before { [front, self] request, key in
                    guard request == .get, key == directory else { return }
                    front.before(nil)
                    front.after(nil)
                    try await joined(keys).addNode()
                }
            }
            #expect(try await a.engine.completeCycle().error == nil)
            front.after(nil)
        } else {
            let cycle = await a.engine.cycle(.now)
            #expect(cycle.state == .firstSyncPending)
            #expect(cycle.error?.contains("network connection was lost") == true)
            #expect(cycle.next == clock.now + .seconds(30))
            front.before(nil)
            front.after(nil)
            #expect(await bucket.keys == [directory])
            if isJoined {
                devices.append(try await joined(keys))
                try await devices[1].addNode()
                _ = try await devices[1].engine.completeCycle()
            }
            clock.advance(by: .seconds(30))
            #expect(await a.engine.cycle().error == nil)
        }
        #expect(try await !a.store.syncState().isFirstSyncPending)
        try await expectEqual(devices)
    }

    /// The create failed, so it lists again before it sends it once more.
    @Test func failedCreate() async throws {
        let keys = InMemoryGraphKeyStore()
        let a = try await device(try await local(), keys)
        _ = try await setup(keys).add(a.store, to: front)
        await bucket.inject(.init(.put))
        let requests = Shared<[HookedStore.Request]>([])
        front.before { request, _ in requests.change { $0.append(request) } }
        #expect(await a.engine.cycle(.now).error == nil)
        #expect(requests.value.starts(with: [.list, .put, .get, .list, .put]))
        try await expectEqual([a, try await joined(keys)])
    }

    /// The create failed for this device, and then takes effect all the same.
    @Test func lateCreate() async throws {
        let keys = InMemoryGraphKeyStore()
        let a = try await device(try await local(), keys)
        _ = try await setup(keys).add(a.store, to: front)
        let graphKeys = GraphKeys(
            graph: testGraph, key: GraphKey(bytes: await keys.items(of: testGraph).first!.value)!)
        let own = try await a.store.deviceID()
        let late = try graphKeys.seal(
            DeviceDirectory(graph: testGraph, devices: [own]).encoded(), as: .directory)
        for step in [HookedStore.Request.get, .list, .put] {
            let copy = try await device(try a.copy(), keys)
            for key in await bucket.keys { try await bucket.delete(key) }
            let puts = Shared(0), uses = Shared(0)
            front.before { request, _ in
                guard request == .put, puts.change({ $0 += 1; return $0 }) == 1 else { return }
                throw InMemoryObjectStore.Fault(.put).error
            }
            front.after { [bucket, directory] request, _ in
                guard request == step, uses.change({ $0 += 1; return $0 }) == 1 else { return }
                _ = try await bucket.put(directory, .data(late), if: .absent)
            }
            let error = await copy.engine.cycle(.now).error
            #expect(error == nil, "\(step)")
            front.before(nil)
            front.after(nil)
            #expect(try await !copy.store.syncState().isFirstSyncPending)
        }
    }

    /// Whatever else is there stays, and nothing is sent.
    @Test func foreignPlaces() async throws {
        let mine = testKeys()
        let other = GraphKeys(graph: testGraph, key: try .random())
        func sealed(_ keys: GraphKeys, _ content: Data) throws -> Data {
            try keys.seal(content, as: .directory)
        }
        let theirs = DeviceDirectory(graph: testGraph, devices: [testDevice(1)])
        for (objects, parts) in [
            ([directory: try sealed(mine, theirs.encoded())],
                ["graph-already-exists", "ge sync join --merge", "another copy"]),
            ([directory: try sealed(mine, DeviceDirectory(graph: testGraph, devices: []).encoded())],
                ["graph-already-exists"]),
            ([directory: try sealed(other, theirs.encoded())],
                ["graph-already-exists", other.id.hex, "ge sync join --merge", "another prefix"]),
            ([directory: Data("nonsense".utf8)], ["graph-already-exists", "damaged"]),
            ([directory: try sealed(
                mine,
                CBOR.array([.unsigned(1), .bytes(testGraph.bytes), .text("x")]).encoded())],
                ["graph-already-exists", "damaged"]),
            ([directory: try sealed(mine, CBOR.array([.unsigned(2)]).encoded())],
                ["upgrade-needed"]),
            ([root + "ops/v2/x": Data([1])], ["graph-already-exists", "no graph that can be joined"]),
            ([root + "blobs/v1/x": Data([1])], ["graph-already-exists"]),
        ] as [([String: Data], [String])] {
            let keys = InMemoryGraphKeyStore(mine)
            let a = try await device(try await local(), keys)
            // It couldn't look.
            #expect(try await setup(keys).add(a.store, to: nil) == .switched(couldNotLook: nil))
            for (key, data) in objects { try await bucket.put(key, .data(data)) }
            let error = try #require(await a.engine.cycle(.now).error)
            for part in parts { #expect(error.contains(part)) }
            try await expectStopped(a, keys, parts[0])
            // This engine doesn't ask again. The next one does.
            for key in objects.keys { try await bucket.delete(key) }
            let requests = await bucket.requestCounts
            clock.advance(by: .seconds(86_400))
            #expect(await a.engine.cycle(.now).state == .firstSyncPending)
            #expect(await bucket.requestCounts == requests)
            let again = try await device(try a.copy(), keys)
            #expect(try await again.engine.completeCycle().error == nil)
            try await expectEqual([again, try await joined(keys)])
            for key in await bucket.keys { try await bucket.delete(key) }
        }
    }

    /// A copy that the check has stopped, since another one was added before.
    func stopped() async throws -> (TestDevice, InMemoryGraphKeyStore) {
        let keys = InMemoryGraphKeyStore(testKeys())
        let original = try await device(try await local(), keys)
        let copy = try await device(try original.copy(), keys)
        _ = try await setup(keys).add(copy.store, to: nil)
        _ = try await setup(keys).add(original.store, to: front)
        #expect(try await original.engine.completeCycle().error == nil)
        #expect(await copy.engine.cycle(.now).error?.contains("graph-already-exists") == true)
        return (copy, keys)
    }

    /// The reason stays while a new engine has no answer of its own: it is flushed
    /// first, or stopped while it looks, or has no network. An answer replaces it.
    @Test func reasonStays() async throws {
        let (copy, keys) = try await stopped()
        let reason = try #require(try await copy.store.syncText("last_error"))

        let flushed = try await device(try copy.copy(), keys)
        #expect(await flushed.engine.cycle(.flush).error == reason)
        #expect(try await flushed.store.syncText("last_error") == reason)

        let cut = try await device(try copy.copy(), keys)
        front.before { [engine = cut.engine] request, _ in
            if request == .list { await engine.stop() }
        }
        await cut.engine.run()
        #expect(try await cut.store.syncText("last_error") == reason)

        let offline = try await device(try copy.copy(), keys)
        front.before { _, _ in throw InMemoryObjectStore.Fault(.list).error }
        for _ in 0..<2 {
            #expect(await offline.engine.cycle(.now).error == reason)
            #expect(try await offline.store.syncText("last_error") == reason)
        }
        front.before(nil)

        // Another answer.
        let newer = try testKeys().seal(CBOR.array([.unsigned(2)]).encoded(), as: .directory)
        try await bucket.put(directory, .data(newer))
        let outdated = try await device(try copy.copy(), keys)
        #expect(await outdated.engine.cycle(.now).error?.contains("upgrade-needed") == true)
        #expect(
            try await outdated.store.syncText("last_error")?.contains("upgrade-needed") == true)

        // The configuration names another bucket.
        let changed = try await device(try copy.copy(), keys, otherRemote)
        #expect(await changed.engine.cycle(.now).error?.contains("remote-changed") == true)

        // The check passes.
        let again = try await device(try copy.copy(), keys)
        for key in await bucket.keys { try await bucket.delete(key) }
        #expect(await again.engine.cycle(.now).error == nil)
        #expect(try await again.store.syncText("last_error") == nil)
    }

    /// Who waits for a file learns the reason at once too, except from a new engine that hasn't
    /// tried anything yet.
    @Test(arguments: [SyncEngine.Occasion.due, .now])
    func wantsAreRefused(occasion: SyncEngine.Occasion) async throws {
        let (copy, keys) = try await stopped()
        func reason(_ device: TestDevice, _ content: String) async throws -> String? {
            let file = ContentHash(of: Data(content.utf8))
            try await device.store.want(file)
            _ = try await device.engine.serveWants()
            return try await device.store.want(for: file)?.error
        }
        _ = await copy.engine.cycle(occasion)
        #expect(try await reason(copy, "a")?.contains("(graph-already-exists)") == true)

        let new = try await device(try copy.copy(), keys)
        _ = await new.engine.cycle(.flush)
        #expect(try await reason(new, "b") == nil)
        front.before { _, _ in throw InMemoryObjectStore.Fault(.list).error }
        _ = await new.engine.cycle(occasion)
        #expect(try await reason(new, "c")?.contains("(graph-already-exists)") == true)
    }

    /// It is about a bucket that the graph has left.
    @Test func reasonGoesWithTheBucket() async throws {
        let (copy, keys) = try await stopped()
        let moved = try await device(try copy.copy(), keys, otherRemote)
        try await moved.store.move(to: otherRemote)
        #expect(await moved.engine.cycle(.flush).error == nil)
        #expect(try await moved.store.syncText("last_error") == nil)
        #expect(try await moved.store.syncState().isFirstSyncPending)
    }

    /// The key arrives, and then the check finds the place taken.
    @Test func keyNoticeGoes() async throws {
        let keys = InMemoryGraphKeyStore(testKeys())
        let original = try await device(try await local(), keys)
        let added = try await device(try original.copy(), keys)
        _ = try await setup(keys).add(added.store, to: nil)
        // The directory is copied to a device that doesn't have the key yet.
        let late = InMemoryGraphKeyStore()
        let copy = try await device(try added.copy(), late)
        #expect(await copy.engine.cycle(.now).error?.contains("key-needed") == true)
        #expect(try await copy.store.notices().contains { $0.contains("key-needed") })
        _ = try await setup(keys).add(original.store, to: front)
        #expect(try await original.engine.completeCycle().error == nil)
        await late.add(testKeys())
        clock.advance(by: .seconds(30))
        #expect(await copy.engine.cycle().error?.contains("graph-already-exists") == true)
        #expect(try await copy.store.notices() == [])
    }

    /// Graphs under one prefix have nothing to do with each other.
    @Test func otherGraphs() async throws {
        let neighbour = root.replacing("07", with: "08") + "devices/v1/directory"
        try await bucket.put(neighbour, .data(Data([1])))
        let keys = InMemoryGraphKeyStore()
        let a = try await device(try await local(), keys)
        #expect(try await setup(keys).add(a.store, to: front) == .switched(couldNotLook: nil))
        #expect(try await a.engine.completeCycle().error == nil)
        #expect(await bucket.object(neighbour) == Data([1]))
    }

    /// The bucket can't be reached, so `add` goes on, and the check stops a copy
    /// whose original was added before.
    @Test func addWithoutANetwork() async throws {
        let keys = InMemoryGraphKeyStore()
        let original = try await local()
        let copy = temporaryGraphDirectory("copy")
        try FileManager.default.createDirectory(
            at: copy.deletingLastPathComponent(), withIntermediateDirectories: true)
        try FileManager.default.copyItem(at: original, to: copy)
        let a = try await device(original, keys), b = try await device(copy, keys)
        _ = try await setup(keys).add(a.store, to: front)
        _ = try await a.engine.completeCycle()
        front.before { _, _ in throw InMemoryObjectStore.Fault(.list).error }
        guard case .switched(let reason?) = try await setup(keys).add(b.store, to: front)
        else { throw Stopped() }
        #expect(reason.contains("NSURLErrorDomain"))
        // Who wants a file isn't to wait in vain.
        let wanted = ContentHash(of: Data("wanted".utf8))
        try await b.store.want(wanted)
        for wait in [30, 60, 120] {
            let cycle = await b.engine.cycle(.due)
            #expect(cycle.state == .firstSyncPending)
            #expect(cycle.next == clock.now + .seconds(wait))
            clock.advance(by: .seconds(wait))
            #expect(try await b.engine.serveWants() == nil)
            #expect(try await b.store.want(for: wanted)?.error == cycle.error)
        }
        front.before(nil)
        #expect(await b.engine.cycle().error?.contains("graph-already-exists") == true)
        #expect(try await b.engine.serveWants() == nil)
        #expect(
            try await b.store.want(for: wanted)?.error?.contains("graph-already-exists") == true)
        try await expectStopped(b, keys)
    }

    /// The key arrives later than the database, such as with a copy of it.
    @Test func lacksTheKey() async throws {
        let keys = InMemoryGraphKeyStore()
        let a = try await device(try await local(), keys)
        _ = try await setup(keys).add(a.store, to: front)
        let id = try #require(try await a.store.syncState().key)
        let empty = InMemoryGraphKeyStore(GraphKeys(graph: testGraph, key: try .random()))
        let copy = try await device(try a.copy(), empty)
        #expect(await copy.engine.cycle(.now).error?.contains("key-needed") == true)
        #expect(await bucket.keys == [])
        await empty.set(await keys.items(of: testGraph)[id], graph: testGraph, id: id)
        clock.advance(by: .seconds(30))
        #expect(await copy.engine.cycle().error == nil)
        #expect(try await copy.store.notices() == [])
    }

    /// A flush doesn't wait for the check.
    @Test func flush() async throws {
        let keys = InMemoryGraphKeyStore()
        let a = try await device(try await local(), keys)
        _ = try await setup(keys).add(a.store, to: nil)
        #expect(await a.engine.cycle(.flush).next == clock.now)
        #expect(await bucket.requestCounts == [:])
    }

    /// The bucket was mistyped. The check is made in the right one.
    @Test(arguments: [false, true]) func otherBucket(isTaken: Bool) async throws {
        let keys = InMemoryGraphKeyStore(testKeys())
        let a = try await device(try await local(), keys)
        _ = try await setup(keys).add(a.store, to: nil)
        if isTaken {
            let theirs = DeviceDirectory(graph: testGraph, devices: [testDevice(1)])
            try await bucket.put(
                directory, .data(try testKeys().seal(theirs.encoded(), as: .directory)))
        }
        let requests = await bucket.requestCounts
        let moved = try await device(try a.copy(), keys, otherRemote)
        #expect(await moved.engine.cycle(.now).state == .remoteChanged)
        #expect(await bucket.requestCounts == requests)
        try await moved.store.move(to: otherRemote)
        let cycle = try await moved.engine.completeCycle()
        #expect(cycle.error?.contains("graph-already-exists") == (isTaken ? true : nil))
        #expect(try await moved.store.syncState().isFirstSyncPending == isTaken)
        #expect(try await moved.store.unsentIDs().isEmpty == !isTaken)
    }

    // MARK: Two copies

    /// Two copies are added at once, and one goes on at any request of the other.
    /// One syncs, and the other stops, with one key and with two. The step of a
    /// merge then brings everything together.
    @Test(arguments: [false, true], [false, true])
    func twoCopies(haveOneKey: Bool, couldLook: Bool) async throws {
        var step = 0
        var isDone = false
        while !isDone {
            let test = FirstSyncTests()
            let original = try await test.local()
            let a = try await test.device(
                original, InMemoryGraphKeyStore())
            let keys = [InMemoryGraphKeyStore(), InMemoryGraphKeyStore()]
            if haveOneKey { for keys in keys { await keys.add(testKeys()) } }
            let devices = [
                try await test.device(try a.copy(), keys[0]),
                try await test.device(try a.copy(), keys[1]),
            ]
            for device in devices { try await device.addNode() }
            let events = Shared(0)
            let seconds = Shared<URL?>(nil)
            let other: @Sendable () async throws -> Void = { [step] in
                guard events.change({ $0 += 1; return $0 }) == step + 1 else { return }
                do {
                    _ = try await test.setup(keys[1]).add(
                        devices[1].store, to: couldLook ? test.bucket : nil)
                } catch is GraphAlreadyExists {}
                let second = try await TestDevice(
                    test.bucket, test.clock, at: try devices[1].copy(), keys: keys[1])
                _ = try await second.engine.completeCycle()
                // The database goes on where that engine left it.
                try await second.store.run("PRAGMA wal_checkpoint(TRUNCATE)")
                seconds.change { $0 = second.store.directory }
            }
            test.front.before { _, _ in try await other() }
            test.front.after { _, _ in try await other() }
            do {
                _ = try await test.setup(keys[0]).add(
                    devices[0].store, to: couldLook ? test.front : nil)
            } catch is GraphAlreadyExists {}
            _ = try await devices[0].engine.completeCycle()
            test.front.before(nil)
            test.front.after(nil)
            isDone = events.value <= step
            step += 1
            guard let directory = seconds.value else { break }
            let both = [devices[0], try await test.device(directory, keys[1])]
            for device in both { _ = try await device.engine.completeCycle() }

            var synced: [Int] = []
            for index in 0..<2 where try await both[index].store.syncState().maySync {
                synced.append(index)
            }
            #expect(synced.count == 1)
            guard synced.count == 1 else { return }
            let (winner, loser) = (both[synced[0]], both[1 - synced[0]])
            #expect(try await test.keyIDs().count == 1)
            if try await loser.store.mode() == .synced {
                try await test.expectStopped(loser, keys[1 - synced[0]])
            }
            try await loser.addNode()
            let missing = try await loser.store.changeIDs()
            try await test.expectEqual([winner])
            #expect(try await !winner.store.changeIDs().isSuperset(of: missing))

            // The key has arrived.
            let key = try #require(try await winner.store.syncState().key)
            let item = await keys[synced[0]].items(of: testGraph)[key]
            await keys[1 - synced[0]].set(item, graph: testGraph, id: key)
            try await loser.store.enter(testRemote, key: key)
            let merged = try await test.device(try loser.copy(), keys[1 - synced[0]])
            try await test.expectEqual([merged, winner])
            #expect(try await winner.store.changeIDs().isSuperset(of: missing))
            #expect(try await test.keyIDs() == [key])
        }
        #expect(step > 20)
    }

    // MARK: Interruptions

    /// Stops after every request, transaction and use of the key store. Another
    /// device may join before the first one goes on.
    @Test(arguments: [false, true]) func stopsAnywhere(isJoined: Bool) async throws {
        var step = 0
        var isDone = false
        while !isDone {
            let test = FirstSyncTests()
            let events = Shared(0)
            let isOver = Shared(false)
            let event: @Sendable () throws -> Void = { [step] in
                if !isOver.value, events.change({ $0 += 1; return $0 }) > step { throw Stopped() }
            }
            let memory = InMemoryGraphKeyStore()
            let keys = HookedKeyStore(keys: memory) { try event() }
            let a = try await test.device(try await test.local(), keys)
            test.front.before { _, _ in try event() }
            test.front.after { _, _ in try event() }
            a.didCommit.change { $0 = event }
            _ = try? await test.setup(keys).add(a.store, to: test.front)
            for _ in 0..<2 { _ = try? await a.engine.completeCycle() }
            isDone = events.value <= step
            isOver.change { $0 = true }

            var devices: [TestDevice] = []
            if isJoined, await test.bucket.object(directory) != nil {
                devices.append(try await test.joined(keys))
                try await devices[0].addNode()
                _ = try await devices[0].engine.completeCycle()
            }
            let again = try await test.device(try a.copy(), keys)
            let id = try await again.store.deviceID()
            let wasSynced = try await again.store.mode() == .synced
            let added = try await test.setup(keys).add(again.store, to: test.front)
            #expect((added == .alreadySynced) == wasSynced)
            #expect(try await again.store.deviceID() == id || !wasSynced)
            _ = try await again.engine.completeCycle()
            devices.insert(again, at: 0)
            if !isJoined { devices.append(try await test.joined(keys)) }
            try await test.expectEqual(devices)
            #expect(await memory.items(of: testGraph).count == 1)
            #expect(try await again.store.nodes().count == (devices.count == 2 && isJoined ? 4 : 3))
            step += 1
        }
        #expect(step > 60)
    }

    // MARK: At random

    /// Copies of a local graph that are edited, added, stopped and restarted while
    /// requests fail, and devices that join, in any order. At most one copy syncs,
    /// no other sends anything, and after the others have merged, every device
    /// holds every edit.
    @Test(arguments: 0..<SyncEngineTests.seeds) func anyFirstSync(seed: Int) async throws {
        var random = SplitMix(state: UInt64(seed) &* 0x9e37_79b9 &+ 11)
        func chance(_ percent: Int) -> Bool { Int.random(in: 0..<100, using: &random) < percent }
        let faults = Shared((percent: 0, random: SplitMix(state: UInt64(seed) &+ 55)))
        let hook: HookedStore.Hook = { _, _ in
            if faults.change({ Int.random(in: 0..<100, using: &$0.random) < $0.percent }) {
                throw InMemoryObjectStore.Fault(.get).error
            }
        }
        front.before(hook)
        front.after(hook)
        let editor = SyncEngineTests()
        struct Member {
            var device: TestDevice
            var keys: InMemoryGraphKeyStore
            var isCopy: Bool
        }
        let original = try await device(try await local(), InMemoryGraphKeyStore())
        let shared = InMemoryGraphKeyStore()
        let isShared = chance(50)
        var members: [Member] = []
        for _ in 0..<3 {
            let keys = isShared ? shared : InMemoryGraphKeyStore()
            members.append(Member(
                device: try await device(try original.copy(), keys), keys: keys, isCopy: true))
        }
        for _ in 0..<60 {
            let index = Int.random(in: 0..<members.count, using: &random)
            let some = members[index]
            faults.change { [percent = chance(50) ? 0 : 20] in $0.percent = percent }
            if chance(20) {
                let left = Shared(Int.random(in: 0..<12, using: &random))
                some.device.didCommit.change {
                    $0 = { if left.change({ $0 -= 1; return $0 }) < 0 { throw Stopped() } }
                }
            }
            switch Int.random(in: 0..<100, using: &random) {
            case ..<30:
                if try await some.device.store.maintenance() == nil {
                    some.device.didCommit.change { $0 = {} }
                    try await editor.edit(some.device.store, &random)
                }
            case ..<45:
                _ = try? await setup(some.keys).add(
                    some.device.store, to: chance(60) ? front : nil)
            case ..<80: _ = try? await some.device.engine.completeCycle()
            case ..<88: clock.advance(by: .seconds([1, 40, 86_400].randomElement(using: &random)!))
            default:
                guard members.count < 6 else { break }
                guard let store = try? await setup(some.keys).join(
                    testGraph, at: temporaryGraphDirectory(), in: front,
                    options: .test(now: { [clock] in clock.wall }))
                else { break }
                members.append(Member(
                    device: try await device(store.directory, some.keys), keys: some.keys,
                    isCopy: false))
            }
            faults.change { $0.percent = 0 }
            if chance(20) {
                members[index].device = try await device(try some.device.copy(), some.keys)
            } else {
                some.device.didCommit.change { $0 = {} }
            }
            #expect(try await keyIDs().count <= 1)
        }

        var written: Set<Data> = []
        for member in members { written.formUnion(try await member.device.store.changeIDs()) }
        for index in members.indices {
            // Engines that had stopped begin again.
            members[index].device = try await device(
                try members[index].device.copy(), members[index].keys)
            if await bucket.keys.isEmpty {
                _ = try await setup(members[index].keys).add(members[index].device.store, to: front)
            }
            _ = try await members[index].device.engine.completeCycle()
        }
        var winners: [Member] = []
        for member in members where member.isCopy {
            if try await member.device.store.syncState().maySync { winners.append(member) }
        }
        #expect(winners.count == 1)
        guard let winner = winners.first else { return }
        let key = try #require(try await winner.device.store.syncState().key)
        #expect(try await keyIDs() == [key])
        for index in members.indices {
            let member = members[index]
            guard try await !member.device.store.syncState().maySync else { continue }
            #expect(try await member.device.store.unsentIDs() == member.device.store.changeIDs())
            await member.keys.set(
                await winner.keys.items(of: testGraph)[key], graph: testGraph, id: key)
            try await member.device.store.enter(testRemote, key: key)
            members[index].device = try await device(try member.device.copy(), member.keys)
        }
        try await expectEqual(members.map(\.device))
        #expect(try await winner.device.store.changeIDs().isSuperset(of: written))
    }
}
