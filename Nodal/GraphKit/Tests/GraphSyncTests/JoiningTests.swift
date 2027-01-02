import Foundation
import GraphEncryption
import GraphLog
import GraphStore
import Testing
import VectorBytes
@testable import GraphLogStore
@testable import GraphSync

/// A new device of a graph that is in the bucket
/// (docs/storage-sync/rebuilding-and-recovery.md, New devices).
@Suite(.removingGraphs) struct JoiningTests {
    let test = FirstSyncTests()
    var bucket: InMemoryObjectStore { test.bucket }
    var front: HookedStore { test.front }
    var clock: TimeBox { test.clock }
    let keys = InMemoryGraphKeyStore(testKeys())

    /// A device that has synced so many changes, each in a segment of its own.
    func first(_ changes: Int = 5) async throws -> TestDevice {
        let device = try await TestDevice(front, clock, keys: keys)
        try await device.store.requestRepair()
        for number in 0...changes {
            if number > 0 { try await device.addNode() }
            #expect(try await device.engine.completeCycle().error == nil)
        }
        return device
    }

    /// Begins a join, without its engine having done anything.
    func join(at directory: URL = temporaryGraphDirectory()) async throws -> TestDevice {
        let store = try await test.setup(keys).join(
            testGraph, at: directory, in: front, options: .test(now: { [clock] in clock.wall }))
        return try await test.device(store.directory, keys)
    }

    func expectNoWrites(_ store: LogStore) async throws {
        let before = try await store.changeIDs()
        await #expect(throws: GraphStoreError.inMaintenance(.joining)) {
            try await store.write { _ = try $0.createNode() }
        }
        await #expect(throws: GraphStoreError.inMaintenance(.joining)) {
            try await store.want(ContentHash(of: Data()))
        }
        await #expect(throws: GraphStoreError.inMaintenance(.joining)) {
            try await store.requestRepair()
        }
        #expect(try await store.changeIDs() == before)
    }

    func failSegments(after count: Int) {
        let gets = Shared(0)
        front.before { request, key in
            guard request == .get, key.contains("/ops/v1/") else { return }
            if gets.change({ $0 += 1; return $0 }) > count {
                throw InMemoryObjectStore.Fault(.get).error
            }
        }
    }

    // MARK: The history

    @Test func readsTheHistory() async throws {
        let a = try await first()
        let b = try await join()
        let id = try await b.store.deviceID()
        #expect(try await b.store.syncState().key == testKeys().id)
        #expect(try await b.store.historyProgress() == HistoryProgress(read: 0))
        try await expectNoWrites(b.store)

        // Only two segments arrive.
        failSegments(after: 2)
        #expect(await b.engine.cycle(.now).error != nil)
        let progress = try #require(try await b.store.historyProgress())
        #expect(progress == HistoryProgress(read: 2, total: 5))
        #expect("\(progress)" == "Reading the history: 2 of 5 segments")
        #expect(progress.percent == 40)
        #expect("\(HistoryProgress(read: 12_400, total: 72_926))"
            == "Reading the history: 12,400 of 72,926 segments")
        // Another program sees the same.
        let other = try LogStore(at: b.store.directory, options: .test())
        #expect(try await other.historyProgress() == progress)
        #expect(try await b.store.nodes().count == 3)
        try await expectNoWrites(b.store)
        // It isn't one of the graph's devices yet.
        let remote = RemoteGraph(store: bucket, prefix: "", keys: testKeys())
        guard case .found(let version) = try await remote.directory(),
            case .valid(let directory) = version.content
        else { throw Stopped() }
        #expect(!directory.devices.contains(id))
        #expect(try await remote.status(of: id) == .absent)

        // Another engine goes on with what is left.
        front.before(nil)
        let fetched = front.gets.filter { $0.key.contains("/ops/v1/") }
        let c = try await test.device(try b.copy(), keys)
        #expect(try await c.engine.completeCycle().error == nil)
        let again = front.gets.filter { $0.key.contains("/ops/v1/") }
        #expect(again.values.reduce(0, +) - fetched.values.reduce(0, +) == 3)
        #expect(try await c.store.historyProgress() == nil)
        #expect(try await c.store.count("sync_state WHERE key = 'joining_total'") == 0)
        guard case .found(let status) = try await remote.status(of: id),
            case .valid(let content) = status.content
        else { throw Stopped() }
        #expect(content.count == 0 && content.lastIDs.count == 1)
        try await c.addNode()
        try await test.expectEqual([a, c])
        #expect(try await a.store.devices().count == 2)
    }

    /// The log of the other device is listed page by page too, each of which takes more than half the
    /// time after which a program that waits for the history gives up.
    @Test(.timeLimit(.forHangs)) func slowListingOfALog() async throws {
        let a = try await first(10)
        let log = "/ops/v1/\(try await a.store.deviceID().hex)/"
        let b = try await join()
        let slow = SlowPages(b.store, clock)
        front.before { request, key in
            if request == .list, key.hasSuffix(log) { try await slow.wait() }
        }
        async let isSeen = slow.seesTheEnd { $0.maintenance != .joining }
        #expect(try await b.engine.completeCycle().error == nil)
        #expect(try await isSeen)
        #expect(slow.pages > 2)
    }

    /// A change of more than 12 MB, as an import can be, arrives in four parts. Each takes that long.
    /// If always the same part fails, the program gives up in the second try, although parts arrive.
    @Test(.timeLimit(.forHangs), arguments: [false, true])
    func slowPartsOfASegment(isFailing: Bool) async throws {
        let a = try await first(0)
        try await a.store.write { change in
            for number in UInt8(0)..<7 {
                let data = DataContent.inline(Data(repeating: number, count: 2 * 1_024 * 1_024))
                try change.setData(data, of: try change.createNode())
            }
        }
        #expect(try await a.engine.completeCycle().error == nil)
        let b = try await join()
        let slow = SlowPages(b.store, clock)
        front.before { request, key in
            guard request == .get, key.contains("/ops/v1/") else { return }
            try await slow.wait(
                .seconds(isFailing ? 45 : 60), isAfterProgress: slow.pages < 3 || !isFailing)
            if isFailing, slow.pages % 3 == 0 { throw Stopped() }
        }
        async let isSeen = slow.seesTheEnd { $0.maintenance != .joining }
        if isFailing {
            while !slow.isOver, slow.pages < 12 { _ = await b.engine.cycle(.now) }
            front.before(nil)
        }
        #expect(try await b.engine.completeCycle().error == nil)
        #expect(try await isSeen == !isFailing)
        #expect(isFailing ? 5...6 ~= slow.pages : slow.pages == 4)
        try await test.expectEqual([a, b])
    }

    /// The graph has a device, and nothing was ever written.
    @Test func emptyGraph() async throws {
        let a = try await first(0)
        let b = try await join()
        #expect(await b.engine.cycle(.now).error == nil)
        #expect(try await b.store.historyProgress() == nil)
        try await b.addNode()
        try await test.expectEqual([b, a])
    }

    /// The first change of a graph waits for its files, and other devices join meanwhile. An
    /// edit goes ahead of it. Programs that open the empty graph there add the system nodes.
    @Test(arguments: [false, true]) func joinsDuringTheFirstUpload(isOpened: Bool) async throws {
        let options = LogStore.Options.test(now: { [clock] in clock.wall })
        let local = try LogStore.create(at: temporaryGraphDirectory(), graph: testGraph, options: options)
        let file = try local.content(Data(repeating: 1, count: 3_000))
        try await local.write { try $0.setData(file, of: try $0.createNode()) }
        _ = try await test.setup(keys).add(local, to: front)
        let a = try await test.device(local.directory, keys)
        front.before { request, key in
            if request == .put, key.contains("/blobs/") { throw InMemoryObjectStore.Fault(.put).error }
        }
        _ = try await a.engine.completeCycle()

        let b = try await join()
        func line(_ device: TestDevice) async throws -> String {
            var state = try await GraphSyncState(of: device.store, nil)
            (state.isConfigured, state.isRunning) = (true, true)
            return state.line(state.problems(of: device.store.directory, advice: .ge))
        }
        #expect(await b.engine.cycle(.now).error == nil)
        #expect(try await b.store.historyProgress() == nil)
        if isOpened {
            try await b.store.ensureSystemNodes()
            #expect(await b.engine.cycle(.now).error == nil)
        }
        #expect(try await b.store.awaitedHistory() == .all)
        #expect(try await line(b) == "No other device has sent anything of this graph yet")
        #expect(try await a.store.awaitedHistory() == nil)

        try await a.addNode()
        _ = try await a.engine.completeCycle()
        #expect(await b.engine.cycle(.now).error == nil)
        #expect(try await b.store.count("change WHERE state <> 0") == (isOpened ? 2 : 1))
        #expect(try await b.store.awaitedHistory() == .beginning)
        #expect(try await line(b) == "Another device hasn't sent the beginning of this graph yet")

        // A complete listing says it too, and nothing has to be done.
        clock.advance(by: .seconds(86_400))
        #expect(await b.engine.cycle(.now).error == nil)
        let notice = try #require(try await b.store.notices().first)
        let id = try await a.store.deviceID().hex.prefix(6)
        #expect(notice == """
            changes missing: The bucket lacks 1 change (Mac (\(id)): 1), probably not sent yet, since the \
            files of a change go first. ge sync status on the device that wrote it says when \
            everything is sent. If it does and this notice stays, or if that device is gone, run ge \
            sync repair on every other device and on backups (changes-missing)
            """)
        #expect(try await line(b) == "Another device hasn't sent everything yet")

        front.before(nil)
        try await test.expectEqual([a, b])
        #expect(try await b.store.awaitedHistory() == nil)
        #expect(try await line(b).hasPrefix("Up to date"))
    }

    /// The bucket lost the beginning, so nobody is about to send it.
    @Test func lostBeginning() async throws {
        let a = try await first(3)
        let key = await bucket.keys.filter { $0.contains("/ops/v1/") }.sorted()[0]
        try await bucket.delete(key)
        let b = try await join()
        for _ in 0..<2 { _ = await b.engine.cycle(.now) }
        #expect(try await b.store.count("change WHERE state <> 0") == 2)
        #expect(try await b.store.awaitedHistory() == nil)
        let notice = try #require(try await b.store.notices().first)
        #expect(notice.contains("this device holds 0 of them. Run ge sync repair on every other device"))
        #expect(!LogStore.isAboutUnsent(notice: notice))
        try await a.store.requestRepair()
        _ = try await a.engine.completeCycle()
        try await test.expectEqual([a, b])
    }

    /// The total also has the segments that no status announces.
    @Test func totalWithoutStatuses() async throws {
        let a = try await first()
        try await bucket.delete(
            "\(testGraph.hex)/\(ObjectName.status(try await a.store.deviceID()).path)")
        let b = try await join()
        failSegments(after: 2)
        _ = await b.engine.cycle(.now)
        #expect(try await b.store.historyProgress() == HistoryProgress(read: 2, total: 5))
    }

    /// Another device goes on sending while the join is held up.
    @Test func totalGrows() async throws {
        let a = try await first()
        let b = try await join()
        failSegments(after: 2)
        _ = await b.engine.cycle(.now)
        #expect(try await b.store.historyProgress() == HistoryProgress(read: 2, total: 5))
        front.before(nil)
        for _ in 0..<4 {
            try await a.addNode()
            _ = try await a.engine.completeCycle()
        }
        failSegments(after: 0)
        _ = await b.engine.cycle(.now)
        #expect(try await b.store.historyProgress() == HistoryProgress(read: 2, total: 9))
        // More can have come than the listing showed.
        try await b.store.run("UPDATE sync_state SET value = 1 WHERE key = 'joining_total'")
        #expect(try await b.store.historyProgress() == HistoryProgress(read: 2, total: 2))
        front.before(nil)
        #expect(await b.engine.cycle(.now).error == nil)
        try await test.expectEqual([a, b])
    }

    /// Progress is told as the segments come.
    @Test func progressGrows() async throws {
        _ = try await first(4)
        let b = try await join()
        let seen = Shared<[Int]>([])
        b.didCommit.change { [store = b.store] in
            $0 = {
                let read = try store.assumeIsolated { try $0.historyProgress()?.read }
                if let read { seen.change { if $0.last != read { $0.append(read) } } }
            }
        }
        _ = await b.engine.cycle(.now)
        #expect(seen.value == [0, 1, 2, 3, 4])
    }

    /// The graph has a history of its own in the bucket that the entry names now. Read into this
    /// device, the two would mix, and could never be told apart again.
    @Test func entryChangedMeanwhile() async throws {
        let a = try await first()
        let b = try await join()
        failSegments(after: 2)
        _ = await b.engine.cycle(.now)
        front.before(nil)
        let elsewhere = InMemoryObjectStore(pageSize: 3)
        let other = try await TestDevice(elsewhere, clock, remote: otherRemote, keys: keys)
        for _ in 0..<3 {
            try await other.addNode()
            #expect(try await other.engine.completeCycle().error == nil)
        }
        let changes = try await b.store.changeIDs()
        let requests = await elsewhere.requestCounts

        let changed = try await TestDevice(
            elsewhere, clock, at: try b.copy(), remote: otherRemote, keys: keys)
        for occasion in [SyncEngine.Occasion.now, .due, .flush] {
            let cycle = try await changed.engine.completeCycle(occasion)
            #expect(cycle.state == .remoteChanged)
            #expect(cycle.error?.contains("(remote-changed)") == true)
            // Both refuse, since the graph is incomplete.
            for command in ["ge sync repair", "--merge"] {
                #expect(cycle.error?.contains(command) == false)
            }
            clock.advance(by: .seconds(86_400))
        }
        #expect(await elsewhere.requestCounts == requests)
        #expect(try await changed.store.changeIDs() == changes)
        #expect(try await changed.store.historyProgress() == HistoryProgress(read: 2, total: 5))
        try await expectNoWrites(changed.store)

        // The user corrects the entry.
        let corrected = try await test.device(try changed.copy(), keys)
        #expect(try await corrected.engine.completeCycle().error == nil)
        try await test.expectEqual([a, corrected])
    }

    // MARK: What the bucket lacks

    /// Neither a damaged segment nor a missing one holds up the join. It says what
    /// is missing, and after a repair all is there.
    @Test(arguments: [false, true]) func lostSegment(isDamaged: Bool) async throws {
        let a = try await first()
        let key = await bucket.keys.filter { $0.contains("/ops/v1/") }[2]
        if isDamaged {
            try await bucket.put(key, .data(Data("nonsense".utf8)))
        } else {
            try await bucket.delete(key)
        }
        let b = try await join()
        for _ in 0..<2 { _ = await b.engine.cycle(.now) }
        #expect(try await b.store.historyProgress() == nil)
        #expect(try await b.store.nodes().count == 5)
        let notices = try await b.store.notices()
        #expect(notices.contains { $0.contains("(changes-missing)") })
        #expect(notices.contains { $0.contains(key) } == isDamaged)
        try await b.addNode()

        if isDamaged { try await bucket.delete(key) }
        try await a.store.requestRepair()
        _ = try await a.engine.completeCycle()
        try await test.expectEqual([a, b])
    }

    /// One that can't be fetched at all may hold anything, so the join waits.
    @Test func segmentThatCannotBeFetched() async throws {
        let a = try await first()
        let key = await bucket.keys.filter { $0.contains("/ops/v1/") }[2]
        front.before { request, asked in
            if request == .get, asked == key { throw InMemoryObjectStore.Fault(.get).error }
        }
        let b = try await join()
        for _ in 0..<3 {
            #expect(await b.engine.cycle(.now).error?.contains("ops/v1/") == true)
            clock.advance(by: .seconds(86_400))
        }
        #expect(try await b.store.historyProgress() == HistoryProgress(read: 4, total: 5))
        try await expectNoWrites(b.store)
        front.before(nil)
        #expect(await b.engine.cycle(.now).error == nil)
        try await test.expectEqual([a, b])
    }

    /// A change of a newer program waits, one from far ahead of the clock doesn't, and a
    /// file is gone. The join ends.
    @Test func whatHasToWait() async throws {
        let a = try await first(1)
        let file = try a.store.content(Data(repeating: 1, count: 3_000))
        try await a.store.write { try $0.setData(file, of: try $0.createNode()) }
        _ = try await a.engine.completeCycle()
        for key in await bucket.keys where key.contains("/blobs/") { try await bucket.delete(key) }
        let writer = testDevice(1)
        let early = try LogOperation(
            device: writer, previous: nil,
            timestamp: HLC(wall: clock.wall + 3 * 86_400_000, counter: 0), program: "test", zone: 0,
            actions: [.addNode(NodeID("nnnnnnnnnnn1")!, created: nil)]).encoded()
        let newer = CBOR.map([
            0: .unsigned(9), 1: .bytes(writer.bytes), 5: .array([]),
            7: .bytes(Data(repeating: 3, count: 8)),
        ]).encoded()
        let segment = LogSegment.encode(
            graph: testGraph, device: writer, positions: 1...2, operations: [early, newer])
        var tagger = testKeys().segmentTagger
        tagger.update(segment)
        let name = ObjectName.segment(device: writer, positions: 1...2, tag: tagger.tagPrefix)
        try await bucket.put(
            "\(testGraph.hex)/\(name.path)", .data(try testKeys().seal(segment, as: name)))

        let b = try await join()
        #expect(await b.engine.cycle(.now).error == nil)
        #expect(try await b.store.historyProgress() == nil)
        #expect(try await b.store.count("change WHERE state = 1") == 0)
        #expect(try await b.store.nodeExists(NodeID("nnnnnnnnnnn1")!))
        #expect(try await b.store.count("change WHERE state = 2") == 1)
        #expect(try await b.store.notices().contains { $0.contains("(upgrade-needed)") })
        try await b.store.want(file.hash!)
        _ = try await b.engine.serveWants()
        #expect(!b.store.blobs.contains(file.hash!))
        #expect(try await b.store.count("blob_want WHERE error IS NOT NULL") == 1)
        try await b.addNode()
        #expect(try await b.engine.completeCycle().sent == 1)
        clock.advance(by: .seconds(3 * 86_400))
        _ = try await b.engine.completeCycle()
        #expect(try await b.store.nodeExists(NodeID("nnnnnnnnnnn1")!))
    }

    // MARK: Refusals

    /// Nothing is created, and nothing is written to the bucket.
    @Test func refusals() async throws {
        _ = try await first(1)
        let name = test.directory
        let good = try #require(await bucket.object(name))
        let other = GraphKeys(graph: testGraph, key: try .random())
        let elsewhere = GraphID(uncheckedBytes: Data(repeating: 9, count: 16))
        let damaged = InMemoryGraphKeyStore()
        await damaged.set(other.key.bytes, graph: testGraph, id: testKeys().id)
        func seal(_ keys: GraphKeys, _ content: Data) throws -> Data {
            try keys.seal(content, as: .directory)
        }
        func altered(_ index: Int, _ byte: UInt8) -> Data {
            var object = good
            object[index] = byte
            return object
        }
        let foreign = DeviceDirectory(graph: elsewhere, devices: []).encoded()
        let mine = InMemoryGraphKeyStore(testKeys())
        for (graph, keys, object, code) in [
            (elsewhere, mine, good, "graph-not-found"),
            (testGraph, mine, nil, "graph-not-found"),
            (testGraph, InMemoryGraphKeyStore(), good, "key-not-here"),
            (testGraph, InMemoryGraphKeyStore(other), good, "key-not-here"),
            // The same bytes give another key for another graph.
            (testGraph, InMemoryGraphKeyStore(testKeys(elsewhere)), good, "key-not-here"),
            (testGraph, mine, try seal(testKeys(elsewhere), foreign), "key-not-here"),
            (testGraph, damaged, good, "invalid-key-item"),
            (testGraph, mine, Data("nonsense".utf8), "invalid-directory"),
            (testGraph, mine, good.prefix(60), "invalid-directory"),
            (testGraph, InMemoryGraphKeyStore(), good.prefix(60), "invalid-directory"),
            (testGraph, mine, good.dropLast() + [good.last! ^ 1], "invalid-directory"),
            // Another envelope version and another kind, whether or not the key is here.
            (testGraph, mine, altered(3, 2), "invalid-directory"),
            (testGraph, InMemoryGraphKeyStore(), altered(3, 2), "invalid-directory"),
            (testGraph, mine, altered(4, 5), "invalid-directory"),
            (testGraph, InMemoryGraphKeyStore(), altered(4, 5), "invalid-directory"),
            (testGraph, mine, try sealWithoutCheck(foreign, as: .directory, keys: testKeys()),
                "invalid-directory"),
            (testGraph, mine, Data(count: 1_024 * 1_024 + 1), "invalid-directory"),
            (testGraph, mine, try seal(
                testKeys(),
                CBOR.array([.unsigned(1), .bytes(testGraph.bytes), .text("x")]).encoded()),
                "invalid-directory"),
            (testGraph, mine, try seal(testKeys(), CBOR.array([.unsigned(2)]).encoded()),
                "upgrade-needed"),
        ] as [(GraphID, InMemoryGraphKeyStore, Data?, String)] {
            try await bucket.delete(name)
            if let object { try await bucket.put(name, .data(object)) }
            let objects = await bucket.objects()
            let directory = temporaryGraphDirectory()
            await #expect {
                _ = try await test.setup(keys).join(
                    graph, at: directory, in: front, options: .test())
            } throws: { "\($0)".contains(code) }
            #expect(!FileManager.default.fileExists(atPath: directory.path))
            #expect(await bucket.objects() == objects)
        }

        // Damage from transit, and a bucket that can't be reached.
        try await bucket.put(name, .data(good))
        await bucket.damageDownloads(of: name)
        #expect(try await test.setup(mine).find(testGraph, in: front) == testKeys().id)
        await bucket.inject(.init(.get))
        let directory = temporaryGraphDirectory()
        await #expect(throws: ObjectStoreError.self) {
            _ = try await test.setup(mine).join(
                testGraph, at: directory, in: front, options: .test())
        }
        #expect(!FileManager.default.fileExists(atPath: directory.path))
    }

    /// A device without the key gets it from its code. A code that doesn't open
    /// this graph isn't stored, and no error repeats it.
    @Test func keyCodes() async throws {
        let a = try await first(1)
        let elsewhere = GraphID(uncheckedBytes: Data(repeating: 9, count: 16))
        let otherKey = try GraphKey.random()
        try await bucket.put(
            "\(elsewhere.hex)/devices/v1/directory",
            .data(try GraphKeys(graph: elsewhere, key: otherKey).seal(
                DeviceDirectory(graph: elsewhere, devices: [testDevice(1)]).encoded(),
                as: .directory)))
        let code = testKeys().key.code
        let mistyped = String(code.dropLast(3)) + (code.hasSuffix("000") ? "111" : "000")
        let empty = InMemoryGraphKeyStore()
        for (graph, code, expected) in [
            (testGraph, mistyped, "invalid-key-code"), (testGraph, "", "invalid-key-code"),
            (testGraph, try GraphKey.random().code, "wrong-graph-key"),
            // One of another graph that is there, both ways round.
            (testGraph, otherKey.code, "wrong-graph-key"), (elsewhere, code, "wrong-graph-key"),
            (GraphID(uncheckedBytes: Data(repeating: 5, count: 16)), code, "graph-not-found"),
        ] {
            let directory = temporaryGraphDirectory()
            await #expect {
                _ = try await test.setup(empty).join(
                    graph, at: directory, in: front, code: code, options: .test())
            } throws: {
                "\($0)".contains(expected) && (code.isEmpty || !"\($0)".contains(code))
            }
            #expect(!FileManager.default.fileExists(atPath: directory.path))
            for graph in [graph, testGraph, elsewhere] {
                #expect(await empty.items(of: graph) == [:])
            }
        }

        let store = try await test.setup(empty).join(
            testGraph, at: temporaryGraphDirectory(), in: front,
            code: " " + code.uppercased().replacing("-", with: " "),
            options: .test(now: { [clock] in clock.wall }))
        #expect(await empty.items(of: testGraph) == [testKeys().id: testKeys().key.bytes])
        let b = try await test.device(store.directory, empty)
        #expect(await b.engine.cycle(.now).error == nil)
        try await b.addNode()
        try await test.expectEqual([b, a])
    }

    /// The header names the key of the code, but nothing shows that it opens anything.
    @Test func codeWithADamagedDirectory() async throws {
        _ = try await first(1)
        let good = try #require(await bucket.object(test.directory))
        try await bucket.put(test.directory, .data(good.dropLast() + [good.last! ^ 1]))
        let empty = InMemoryGraphKeyStore(), code = testKeys().key.code
        await #expect {
            try await test.setup(empty).find(testGraph, in: front, code: code)
        } throws: { "\($0)".contains("invalid-directory") && !"\($0)".contains(code) }
        #expect(await empty.items(of: testGraph) == [:])
        try await bucket.put(test.directory, .data(good))
        #expect(try await test.setup(empty).find(testGraph, in: front, code: code) == testKeys().id)
        #expect(await empty.items(of: testGraph) == [testKeys().id: testKeys().key.bytes])
    }

    /// An unfinished join was copied to a device without the key. A code is checked
    /// there like that of a new join, and gives it the key.
    @Test func codeForAnUnfinishedJoin() async throws {
        let a = try await first(1)
        let begun = try await join()
        let empty = InMemoryGraphKeyStore()
        let directory = try begun.copy()
        let settings = try await LogStore(at: directory, options: .test()).settings()
        for (code, expected) in [
            (try GraphKey.random().code, "wrong-graph-key"), ("gk1-x", "invalid-key-code"),
        ] {
            await #expect {
                _ = try await test.setup(empty).join(
                    testGraph, at: directory, in: front, code: code, options: .test())
            } throws: { "\($0)".contains(expected) }
        }
        #expect(await empty.items(of: testGraph) == [:])
        #expect(try await LogStore(at: directory, options: .test()).settings() == settings)

        let adds = Shared(0)
        let counting = HookedKeyStore(keys: empty) { adds.change { $0 += 1 } }
        for uses in [4, 6] {
            // The second time, the key is there and isn't stored again.
            _ = try await test.setup(counting).join(
                testGraph, at: directory, in: front, code: testKeys().key.code,
                options: .test())
            #expect(adds.value == uses)
        }
        #expect(await empty.items(of: testGraph) == [testKeys().id: testKeys().key.bytes])
        let b = try await test.device(directory, empty)
        #expect(await b.engine.cycle(.now).error == nil)
        try await test.expectEqual([b, a])
    }

    /// Two programs begin the same join, and the slower one goes on with it. If the
    /// other one's is of another bucket, it doesn't.
    @Test(arguments: [false, true]) func joinedTwiceAtOnce(isOther: Bool) async throws {
        let a = try await first(1)
        let directory = temporaryGraphDirectory()
        front.after { [test, bucket, keys] request, _ in
            guard request == .get, !LogStore.isGraph(directory) else { return }
            _ = try await test.setup(keys, isOther ? otherRemote : testRemote).join(
                testGraph, at: directory, in: bucket, options: .test())
        }
        if isOther {
            await #expect { _ = try await join(at: directory) } throws: {
                "\($0)".contains("merge-needed")
            }
            return
        }
        let b = try await join(at: directory)
        front.after(nil)
        #expect(await b.engine.cycle(.now).error == nil)
        try await test.expectEqual([b, a])
    }

    /// Only a missing or an empty directory is taken, or a join that goes on or has ended.
    @Test func directories() async throws {
        let a = try await first(1)
        func files(_ directory: URL) throws -> [String] {
            try FileManager.default.subpathsOfDirectory(atPath: directory.path).sorted()
        }
        let other = temporaryGraphDirectory()
        try FileManager.default.createDirectory(at: other, withIntermediateDirectories: true)
        try Data("node".utf8).write(to: other.appending(path: "a.json"))
        let requests = await bucket.requestCounts
        for (directory, code) in [
            (other, "directory-not-empty"), (try await test.local(), "merge-needed"),
        ] {
            let before = try files(directory)
            await #expect { _ = try await join(at: directory) } throws: {
                "\($0)".contains(code)
            }
            #expect(try files(directory).filter { !$0.hasSuffix("-shm") && !$0.hasSuffix("-wal") }
                == before.filter { !$0.hasSuffix("-shm") && !$0.hasSuffix("-wal") })
        }
        #expect(await bucket.requestCounts == requests)

        // A join that another program has ended is there already.
        #expect(try await join(at: try a.copy()).store.deviceID() == a.store.deviceID())
        #expect(await bucket.requestCounts == requests)

        // One of another graph or bucket doesn't go on as this one.
        let joining = try await join()
        for setup in [test.setup(keys, otherRemote), test.setup(keys)] {
            let graph = setup.remote == testRemote
                ? GraphID(uncheckedBytes: Data(repeating: 9, count: 16)) : testGraph
            await #expect {
                _ = try await setup.join(
                    graph, at: joining.store.directory, in: front, options: .test())
            } throws: { "\($0)".contains("merge-needed") }
        }

        // What an interrupted creation leaves: nothing, a folder, and a database
        // without tables.
        for step in 0..<3 {
            let directory = temporaryGraphDirectory()
            try FileManager.default.createDirectory(at: directory, withIntermediateDirectories: true)
            if step > 0 {
                try FileManager.default.createDirectory(
                    at: directory.appending(path: "blobs"), withIntermediateDirectories: false)
            }
            if step > 1 {
                try LogStore.openDatabase(in: directory, create: true)
                    .execute("PRAGMA journal_mode = WAL")
            }
            let device = try await join(at: directory)
            #expect(await device.engine.cycle(.now).error == nil)
            #expect(try await device.store.nodes() == a.store.nodes())
        }
    }

    // MARK: Interruptions

    /// Stops after every request and transaction of a join, while the other device
    /// goes on. The same call then goes on with it.
    @Test(arguments: [false, true]) func stopsAnywhere(isEdited: Bool) async throws {
        var step = 0
        var isDone = false
        while !isDone {
            let test = JoiningTests()
            let a = try await test.first(4)
            let events = Shared(0)
            let event: @Sendable () throws -> Void = { [step] in
                if events.change({ $0 += 1; return $0 }) > step { throw Stopped() }
            }
            test.front.before { _, _ in try event() }
            test.front.after { _, _ in try event() }
            var directory = temporaryGraphDirectory()
            var id: DeviceID?
            if let b = try? await test.join(at: directory) {
                id = try await b.store.deviceID()
                b.didCommit.change { $0 = event }
                for _ in 0..<2 { _ = try? await b.engine.completeCycle() }
                directory = try b.copy()
            }
            isDone = events.value <= step
            test.front.before(nil)
            test.front.after(nil)
            if isEdited {
                try await a.addNode()
                _ = try await a.engine.completeCycle()
            }
            let isJoining = try id == nil || LogStore(at: directory, options: .test()).assumeOpen()
            let again = isJoining
                ? try await test.join(at: directory) : try await test.test.device(directory, test.keys)
            let current = try await again.store.deviceID()
            #expect(id == nil || current == id)
            #expect(try await again.engine.completeCycle().error == nil)
            #expect(try await again.store.nodes() == a.store.nodes())
            try await again.addNode()
            try await test.test.expectEqual([again, a])
            #expect(try await a.store.devices().count == 2)
            step += 1
        }
        #expect(step > 50)
    }
}

extension LogStore {
    /// Whether the join hasn't ended.
    nonisolated func assumeOpen() throws -> Bool {
        try SQLiteConnection(
            path: directory.appending(path: Self.databaseFileName).path, create: false
        ).row("SELECT 1 FROM meta WHERE key = 'maintenance'") != nil
    }
}
