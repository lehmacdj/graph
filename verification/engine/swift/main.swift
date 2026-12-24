// Random runs of the real engine: devices with real databases share a bucket
// in memory. It uses only edits, cycles of the engine and copies of the
// database's files, and compares what users see, so it doesn't depend on how
// changes are named.
//
//   EngineRuns FIRST COUNT [requests] [outages] [crash] [between] [copy] [restore]
//              [gone] [status] [plant] [back] [older] [empty]
//              [loss] [ends] [files] [repair] [first] [keys] [trace]
//
//   requests  requests fail, before or after they take effect
//   outages   during some cycles, half of the requests fail
//   crash     an engine is killed at a request, and a new one starts later
//   between   another device edits or syncs between two requests of a cycle,
//             or the same one uploads files there
//   copy      a graph directory is copied, and both are used
//   restore   a graph directory is replaced by an older copy
//   gone      a device disappears for good
//   status    the bucket loses a status or its list of devices
//   plant     somebody without the key deletes a status, and puts junk under
//             the highest position of its log
//   back      the statuses and the list of devices go back to an older copy
//   older     an older copy of the bucket replaces it
//   empty     the bucket loses everything
//   loss      the bucket loses a segment or one of these
//   ends      a log in the bucket loses its last segments
//   files     the bucket loses a file
//   repair    a device is asked for a repair at any time
//   first     the graph begins as two local copies that are both added to the
//             empty bucket, and other devices join. Only one copy may go on.
//   keys      each device has a Keychain of its own, and keys arrive later
//
// At the end the faults stop. If the bucket lost something, every device is
// asked for a repair. Then all sync, some start again, and a new device joins.
// Then all show the same facts: every one that a device added or that a copy
// still held, and that no user removed who saw it. The new device can also
// fetch the data. A fact is a node or a version of a node's data.
//
// Build and run it in this directory. A sandbox may keep the engine from
// creating files for sealed blobs, and then uploads are blocked.
//
//   swift run -c release EngineRuns 0 100 requests crash between copy restore
//
// The system's random sources are replaced, so a seed repeats its run exactly.
import Foundation
import GraphEncryption
import GraphLog
import GraphLogStore
import GraphStore
import GraphSync

struct Random: RandomNumberGenerator {
    var state: UInt64
    mutating func next() -> UInt64 {
        state &+= 0x9e37_79b9_7f4a_7c15
        var z = state
        z = (z ^ (z >> 30)) &* 0xbf58_476d_1ce4_e5b9
        z = (z ^ (z >> 27)) &* 0x94d0_49bb_1331_11eb
        return z ^ (z >> 31)
    }
    mutating func chance(_ p: Double) -> Bool { Double.random(in: 0..<1, using: &self) < p }
}

/// The bucket as the engines see it
final class Requests: ObjectStore, @unchecked Sendable {
    let world: World
    init(_ world: World) { self.world = world }

    private func request<T>(_ key: String, _ body: () async throws -> T) async throws -> T {
        try await world.beforeRequest(key)
        let lost = world.failsNow()
        if lost, world.random.chance(0.5) { throw Self.failure }
        let result = try await body()
        if lost { throw Self.failure }
        try await world.beforeRequest(key)
        return result
    }
    static let failure = ObjectStoreError.transport(
        code: URLError.networkConnectionLost.rawValue, description: "lost", request: "test")

    func put(
        _ key: String, _ content: ObjectContent, if condition: WriteCondition
    ) async throws -> WriteResult {
        try await request(key) { try await world.bucket.put(key, content, if: condition) }
    }
    func get(_ key: String, unless known: ETag?, limit: Int64?) async throws -> ReadResult {
        try await request(key) { try await world.bucket.get(key, unless: known, limit: limit) }
    }
    func get(_ key: String, range: Range<Int64>, of etag: ETag) async throws -> RangeResult {
        try await request(key) { try await world.bucket.get(key, range: range, of: etag) }
    }
    func head(_ key: String) async throws -> ObjectInfo? {
        try await request(key) { try await world.bucket.head(key) }
    }
    func delete(_ key: String) async throws {
        try await request(key) { try await world.bucket.delete(key) }
    }
    func list(
        prefix: String, delimiter: String?, startAfter: String?,
        continuationToken: String?, maxKeys: Int?
    ) async throws -> ListPage {
        try await request(prefix) {
            try await world.bucket.list(
                prefix: prefix, delimiter: delimiter, startAfter: startAfter,
                continuationToken: continuationToken, maxKeys: maxKeys)
        }
    }
}

final class Device {
    let name: String
    var directory: URL
    var store: LogStore?
    var engine: SyncEngine?
    /// Edits since the last cycle after which everything was sent
    var unsent: Set<Int> = []
    var backup: URL?
    var isBusy = false
    /// Nil if all devices share one
    var keys: InMemoryGraphKeyStore?
    /// After a request for a repair, the names of the files that the device then
    /// had, without those that the bucket has lost since
    var asked: Set<String>?
    /// Which add it comes from, or nil if it joined
    var add: Int?
    var hasJoined = false

    init(_ name: String, _ directory: URL) { (self.name, self.directory) = (name, directory) }
}

final class World: @unchecked Sendable {
    var random: Random
    let bucket = InMemoryObjectStore(pageSize: 3)
    let faults: Set<String>
    let root: URL
    let graph = GraphID.random()
    let keys: InMemoryGraphKeyStore
    let start = ContinuousClock.now
    var devices: [Device] = []
    static let remote = SyncRemote(endpoint: "test", bucket: "test", prefix: "")
    static let firstTime: Int64 = 1_800_000_000_000
    var clock = World.firstTime
    var isCalm = false
    var isOut = false
    var crashIn: Int?
    var crash: () -> Void = {}
    /// The engine in a cycle beside which it may upload files
    var beside: SyncEngine?
    var depth = 0
    /// Facts, by the order in which they were added
    var added: Set<Int> = [], removed: Set<Int> = [], mayBeLost: Set<Int> = []
    var nodes: [NodeID: Int] = [:], versions: [ContentHash: Int] = [:]
    /// The node of each version. A node with data exists, whoever removed it.
    var nodeOf: [Int: Int] = [:]
    var names = 0
    var adds = 0
    /// The adds whose devices may go on
    var claims: Set<Int> = []
    /// Edits that were in the bucket after some cycle
    var sent: Set<Int> = []
    /// Joins and repairs that ended too early
    var early: [String] = []
    /// Which device wrote each fact, unless the device was copied since
    var authors: [Int: String] = [:]
    /// Which devices removed each fact, or are copies of one that had
    var removers: [Int: Set<String>] = [:]
    var startsLocal: Bool { faults.contains("first") }
    var seen: [String: Int] = [:]
    var stops: [String: String] = [:]
    /// Whether devices differed until the complete listing
    var late = false
    var steps: [String] = []

    init(seed: UInt64, faults: Set<String>) throws {
        (random, self.faults) = (Random(state: seed), faults)
        seedRandom(seed)
        keys = InMemoryGraphKeyStore(
            World.keys(graph))
        // temporaryDirectory ignores TMPDIR.
        let temporary = ProcessInfo.processInfo.environment["TMPDIR"]
            ?? FileManager.default.temporaryDirectory.path
        root = URL(filePath: temporary).appending(path: "engine-\(UUID())")
        try FileManager.default.createDirectory(at: root, withIntermediateDirectories: true)
    }

    static func keys(_ graph: GraphID) -> GraphKeys {
        GraphKeys(graph: graph, key: GraphKey(bytes: Data(repeating: 1, count: 32))!)
    }

    func blobName(_ hash: ContentHash) -> String {
        "\(graph.hex)/\(ObjectName.blob(World.keys(graph).blobTag(hash)).path)"
    }

    func list(_ facts: Set<Int>) -> String {
        facts.sorted().map(String.init).joined(separator: ", ")
    }

    func note(_ text: String) { steps.append(String(repeating: "  ", count: depth) + text) }
    func count(_ what: String) { seen[what, default: 0] += 1 }

    var options: LogStore.Options {
        LogStore.Options(now: { [unowned self] in clock })
    }

    func open(_ d: Device) throws -> LogStore {
        if let store = d.store { return store }
        let store = LogStore.isGraph(d.directory)
            ? try LogStore(at: d.directory, options: options)
            : try LogStore.create(
                at: d.directory, mode: .synced, graph: graph, remote: World.remote,
                options: options)
        d.store = store
        return store
    }

    func newDevice() -> Device {
        defer { names += 1 }
        let d = Device("d\(names)", root.appending(path: "d\(names)"))
        if faults.contains("keys") { d.keys = InMemoryGraphKeyStore() }
        return d
    }

    /// Two copies of a local graph
    func beginLocally() async throws {
        let d = newDevice()
        d.store = try LogStore.create(at: d.directory, graph: graph, options: options)
        devices.append(d)
        for _ in 0..<Int.random(in: 0..<5, using: &random) { try await edit(d) }
        try copy(d)
    }

    func addDevice() throws -> Device {
        let d = newDevice()
        devices.append(d)
        note("\(d.name) joins")
        // Otherwise it begins with its first cycle.
        if !startsLocal { _ = try open(d) }
        return d
    }

    // MARK: First sync and joining

    func isPresent(_ d: Device) -> Bool { d.store != nil || LogStore.isGraph(d.directory) }

    /// Whether it syncs with the bucket, not only wants to
    func takesPart(_ d: Device) async throws -> Bool {
        guard startsLocal else { return true }
        guard isPresent(d) else { return false }
        let state = try await open(d).syncState()
        return state.mode == .synced && !state.isFirstSyncPending
    }

    func canWrite(_ d: Device) async throws -> Bool {
        guard startsLocal else { return true }
        guard isPresent(d) else { return false }
        return try await open(d).historyProgress() == nil
    }

    /// Adds or joins, if it hasn't yet. False if the device can't sync now.
    func setUp(_ d: Device) async throws -> Bool {
        guard startsLocal else { return true }
        let setup = SyncSetup(
            remote: World.remote, keys: d.keys ?? keys, retries: RetryPolicy(attempts: 3) { _ in })
        let (graph, options, directory) = (graph, options, d.directory)
        do {
            if !isPresent(d) {
                let joined = try await crashable {
                    try await setup.join(
                        graph, at: directory, in: Requests(self), options: options)
                }
                guard let joined else { return try crashed(d) }
                d.store = joined
                note("\(d.name) has begun to join")
                count("joins")
            } else {
                let store = try open(d)
                if try await store.syncState().mode == .synced { return true }
                // The user may take a while.
                if !isCalm, random.chance(0.4) { return false }
                let added = try await crashable {
                    try await setup.add(store, to: Requests(self))
                }
                guard let added else { return try crashed(d) }
                adds += 1
                d.add = adds
                note("\(d.name) is added: \(added)")
                count("adds")
            }
            return true
        } catch {
            note("\(d.name) can't be set up: \(error)")
            let text = "\(error)"
            count("setup refused: " + (text.contains("lost") ? "lost connection"
                : String(text.split(separator: "(").last?.prefix { $0 != ")" } ?? "?")))
            return false
        }
    }

    /// The old program keeps its lock here, so go on with its files.
    func crashed(_ d: Device) throws -> Bool {
        note("\(d.name) crashes")
        count("crashes")
        let to = root.appending(path: "after-crash-\(UUID())")
        if FileManager.default.fileExists(atPath: d.directory.path) {
            try FileManager.default.copyItem(at: d.directory, to: to)
        }
        (d.engine, d.store, d.directory) = (nil, nil, to)
        return false
    }

    /// iCloud Keychain brings all keys to all devices.
    func syncKeys() async throws {
        let stores = devices.compactMap(\.keys)
        for from in stores {
            for (id, key) in try await from.items(of: graph).sorted(by: { $0.key.hex < $1.key.hex }) {
                for to in stores where try await to.items(of: graph)[id] == nil {
                    try await to.add(try GraphKeys(graph: graph, storedKey: key, id: id))
                }
            }
        }
    }

    // MARK: Requests

    func failsNow() -> Bool {
        guard !isCalm, isOut || faults.contains("requests"),
            random.chance(isOut ? 0.5 : 0.04)
        else { return false }
        count("failed requests")
        return true
    }

    func beforeRequest(_ key: String) async throws {
        for d in devices where d.isBusy && d.asked != nil { try await checkRepair(d) }
        if let left = crashIn, depth == 1 {
            crashIn = left - 1
            if left == 0 {
                // The program ends here: what waits for this request never goes on.
                crash()
                await withUnsafeContinuation { (_: UnsafeContinuation<Void, Never>) in }
            }
        }
        if !isCalm, depth == 1, faults.contains("repair"), random.chance(0.02),
            let d = devices.first(where: { $0.isBusy }), let store = d.store,
            try await store.syncState().repair != nil {
            try await ask(d)
            count("second requests during a repair")
        }
        guard !isCalm, depth == 1, faults.contains("between"), random.chance(0.05) else { return }
        // An upload of a file can't wait for itself.
        if let engine = beside, !key.contains("/blobs/"), random.chance(0.3) {
            beside = nil
            count("files beside a cycle")
            _ = try await engine.serveFiles()
            return
        }
        guard let other = devices.filter({ !$0.isBusy }).randomElement(using: &random) else {
            return
        }
        count("steps in between")
        if random.chance(0.4) { try await edit(other) } else { try await pass(other) }
    }

    // MARK: Steps

    func facts(_ d: Device) async throws -> Set<Int> {
        let store = try open(d)
        var facts = Set(try await store.nodes().compactMap { nodes[$0] })
        for node in nodes.keys.sorted(by: { nodes[$0]! < nodes[$1]! }) {
            for version in try await store.dataVersions(of: node) {
                if let hash = version.content.hash { facts.insert(versions[hash]!) }
            }
        }
        return facts
    }

    func edit(_ d: Device) async throws {
        clock += .random(in: 0...50, using: &random)
        guard try await canWrite(d) else { return }
        let store = try open(d)
        let shown = try await store.nodes().filter { nodes[$0] != nil }
            .sorted { nodes[$0]! < nodes[$1]! }
        let node = shown.randomElement(using: &random)
        let fact = added.count
        switch Double.random(in: 0..<1, using: &random) {
        case ..<0.25:
            guard let node else { return }
            // What the user sees goes, and nothing else.
            var gone = try await versionsShown(store, node)
            gone.insert(nodes[node]!)
            _ = try await store.write { try $0.deleteNode(node) }
            remove(gone, d)
            note("\(d.name) removes \(list(gone))")
            count("removals")
        case ..<0.5:
            guard let node else { return }
            let gone = try await versionsShown(store, node)
            // More than 1 KiB becomes a blob.
            let size = random.chance(0.5) ? 2_000 : 0
            let content = try store.content(Data("version \(fact)".utf8) + Data(count: size))
            versions[content.hash!] = fact
            nodeOf[fact] = nodes[node]!
            _ = try await store.write { try $0.setData(content, of: node) }
            remove(gone, d)
            added.insert(fact)
            authors[fact] = d.name
            d.unsent.insert(fact)
            note("\(d.name) writes data \(fact) over \(list(gone))")
            count(size == 0 ? "data" : "blobs")
        default:
            nodes[try await store.write { try $0.createNode() }] = fact
            added.insert(fact)
            authors[fact] = d.name
            d.unsent.insert(fact)
            note("\(d.name) adds node \(fact)")
        }
    }

    func remove(_ facts: Set<Int>, _ d: Device) {
        removed.formUnion(facts)
        for fact in facts { removers[fact, default: []].insert(d.name) }
    }

    func versionsShown(_ store: LogStore, _ node: NodeID) async throws -> Set<Int> {
        Set(try await store.dataVersions(of: node).compactMap {
            $0.content.hash.map { versions[$0]! }
        })
    }

    func pass(_ d: Device, _ given: SyncEngine.Occasion? = nil) async throws {
        depth += 1
        d.isBusy = true
        defer {
            depth -= 1
            d.isBusy = false
        }
        clock += .random(in: 0...50, using: &random)
        let sending = d.unsent
        let occasion = given
            ?? [.now, .now, .now, .due, .due, .flush].randomElement(using: &random)!
        note("\(d.name) syncs (\(occasion))")
        let sentBefore = sent
        guard try await setUp(d) else { return }
        let store = try open(d)
        let engine = try await engine(of: d, store)
        guard let cycle = try await cycle(engine, occasion) else {
            _ = try crashed(d)
            // It can have ended its join before.
            if startsLocal, try await open(d).historyProgress() == nil { d.hasJoined = true }
            return
        }
        if let add = d.add, try await takesPart(d) { claims.insert(add) }
        if startsLocal, d.add == nil, !d.hasJoined, try await store.historyProgress() == nil {
            d.hasJoined = true
            let lacking = sentBefore.subtracting(removed).subtracting(try await facts(d))
            if !lacking.isEmpty { early.append("\(d.name) had joined without \(list(lacking))") }
        }
        let left = try await store.unsentChanges().count
        if left == 0, try await takesPart(d) {
            d.unsent.subtract(sending)
            sent.formUnion(sending)
        }
        let notices = try await store.notices().filter { !$0.contains("a copy of this") }
        stops[d.name] = notices.isEmpty ? nil : notices.joined(separator: "; ")
        if cycle.state != .syncing { stops[d.name, default: ""] += " is \(cycle.state)" }
        if let error = cycle.error {
            count(error.contains("lost") ? "cycles that failed" : "other error: \(error.replacing(#/[0-9a-f]{16,}/#, with: "…").prefix(90))")
            if isCalm { stops[d.name, default: ""] += " \(error)" }
        }
        let report = try await store.repairReport()
        let repaired = try await store.syncState().repair == nil ? report : nil
        try await checkRepair(d)
        let device = try await store.deviceID().hex.prefix(4)
        note("\(d.name) (\(device)) sent \(cycle.sent), \(left) left"
            + (cycle.error.map { ", error: \($0)" } ?? "")
            + (repaired.map { ", repaired: \($0)" } ?? "")
            + (stops[d.name].map { ", says: \($0)" } ?? ""))
    }

    /// When a repair has just ended, the bucket must have the files.
    func checkRepair(_ d: Device) async throws {
        guard let asked = d.asked, let store = d.store,
            try await store.syncState().repair == nil
        else { return }
        let lacking = asked.subtracting(await bucket.keys)
        if !lacking.isEmpty {
            early.append("the repair of \(d.name) ended without \(lacking.count) files")
        }
        d.asked = nil
        count("repairs that ended")
    }

    /// Nil if the engine crashed.
    func cycle(
        _ engine: SyncEngine, _ occasion: SyncEngine.Occasion
    ) async throws -> SyncEngine.Cycle? {
        guard depth == 1 else { return try await engine.completeCycle(occasion) }
        return try await crashable { try await self.steps(engine, occasion) }
    }

    /// Nil if the program crashed.
    func crashable<T: Sendable>(_ body: @escaping () async throws -> T) async throws -> T? {
        guard depth == 1 else { return try await body() }
        defer { (crash, beside) = ({}, nil) }
        return try await withCheckedThrowingContinuation { continuation in
            crash = { continuation.resume(returning: nil) }
            Task {
                do {
                    continuation.resume(returning: try await body())
                } catch {
                    continuation.resume(throwing: error)
                }
            }
        }
    }

    /// Everything that can be done, or some of it in another order
    func steps(
        _ engine: SyncEngine, _ occasion: SyncEngine.Occasion
    ) async throws -> SyncEngine.Cycle {
        if isCalm || !faults.contains("between") || random.chance(0.5) {
            return try await engine.completeCycle(occasion)
        }
        beside = engine
        let cycle = await engine.cycle(occasion)
        beside = nil
        if random.chance(0.3) { return cycle }
        _ = try await engine.serveFiles()
        beside = engine
        return await engine.cycle(occasion)
    }

    func engine(of d: Device, _ store: LogStore) async throws -> SyncEngine {
        if let engine = d.engine { return engine }
        guard let lock = try await EngineLock.tryAcquire(graph: d.directory) else {
            throw Impossible(what: "the engine's lock of \(d.name) is held")
        }
        let cache = d.directory.appending(path: "cache")
        try FileManager.default.createDirectory(at: cache, withIntermediateDirectories: true)
        var options = EngineOptions(cache: cache, deviceName: { "device" }, program: "test")
        options.retries = RetryPolicy(attempts: 3) { _ in }
        options.fetchesInFlight = 1
        options.filesInFlight = 1
        options.now = { [unowned self] in start + .milliseconds(clock - World.firstTime) }
        options.sleep = { [unowned self] in clock += Int64($0 / .milliseconds(1)) }
        let engine = SyncEngine(
            store: store, lock: lock, bucket: Requests(self), remote: World.remote,
            keys: d.keys ?? keys, options: options)
        d.engine = engine
        return engine
    }

    struct Impossible: Error { var what: String }

    /// Closes the database, so that its files are complete.
    func close(_ d: Device) { (d.engine, d.store) = (nil, nil) }

    func copy(_ d: Device) throws {
        guard isPresent(d) else { return }
        close(d)
        let to = newDevice()
        try FileManager.default.copyItem(at: d.directory, to: to.directory)
        (to.unsent, to.keys, to.add, to.hasJoined) = (d.unsent, d.keys, d.add, d.hasJoined)
        to.asked = d.asked
        for (fact, author) in authors where author == d.name { authors[fact] = nil }
        for (fact, names) in removers where names.contains(d.name) {
            removers[fact]!.insert(to.name)
        }
        devices.append(to)
        note("\(to.name) is a copy of \(d.name)")
        count("copies")
    }

    func disk(_ d: Device) throws {
        guard isPresent(d) else { return }
        close(d)
        if let backup = d.backup, random.chance(0.5) {
            d.asked = nil
            d.directory = root.appending(path: "restored-\(UUID())")
            try FileManager.default.copyItem(at: backup, to: d.directory)
            mayBeLost.formUnion(d.unsent)
            d.unsent = []
            note("\(d.name) goes back")
            count("databases that went back")
        } else {
            let to = root.appending(path: "backup-\(UUID())")
            try FileManager.default.copyItem(at: d.directory, to: to)
            d.backup = to
            note("backup of \(d.name)")
        }
    }

    func loseObject(_ key: String) async throws {
        try await bucket.delete(key)
        for d in devices { d.asked?.remove(key) }
    }

    /// The bucket as it was
    var olderBucket: [String: Data]?

    func contents() async throws -> [String: Data] {
        var contents: [String: Data] = [:]
        for key in await bucket.keys {
            if case .object(let object) = try await bucket.get(key, unless: nil) {
                contents[key] = object.data
            }
        }
        return contents
    }

    func replaceBucket() async throws {
        guard let older = olderBucket, random.chance(0.5) else {
            olderBucket = try await contents()
            return note("a copy of the bucket")
        }
        let part = faults.contains("older") ? "/" : "/devices/"
        for key in await bucket.keys where key.contains(part) { try await loseObject(key) }
        for (key, data) in older.sorted(by: { $0.key < $1.key }) where key.contains(part) {
            try await bucket.put(key, .data(data))
        }
        note(part == "/" ? "the bucket goes back" : "the statuses go back")
        count("times that the bucket went back")
    }

    func plant() async throws {
        let statuses = await bucket.keys.filter {
            $0.contains("/devices/") && !$0.hasSuffix("/directory")
        }
        guard let status = statuses.randomElement(using: &random) else { return }
        try await bucket.delete(status)
        let highest = String(format: "%020lld", Int64.max)
        let tag = String(repeating: "5a", count: 16)
        try await bucket.put(
            status.replacingOccurrences(of: "/devices/", with: "/ops/")
                + "/\(highest)-\(highest)-\(tag).seg",
            .data(Data(repeating: 7, count: 100)))
        note("junk in the log of \(status.suffix(32).prefix(4))")
        count("planted names")
    }

    func lose() async throws {
        let kind = faults.contains("loss") && random.chance(0.7) ? "/ops/" : "/devices/"
        let keys = await bucket.keys.filter { $0.contains(kind) }
        guard let key = keys.randomElement(using: &random) else { return }
        try await bucket.delete(key)
        note("the bucket loses \(key.split(separator: "/").suffix(2).joined(separator: "/"))")
        count("lost objects")
    }

    func empty() async throws {
        for key in await bucket.keys { try await loseObject(key) }
        note("the bucket loses everything")
        count("emptied buckets")
    }

    func loseEnd() async throws {
        let segments = await bucket.keys.filter { $0.contains("/ops/") }.sorted()
        guard let last = segments.randomElement(using: &random) else { return }
        // Of one log, whose name comes before that of the segment
        let log = last.prefix(through: last.lastIndex(of: "/")!)
        let end = segments.filter { $0.hasPrefix(log) && $0 >= last }
        for key in end { try await bucket.delete(key) }
        note("the log \(log.suffix(33).prefix(4)) loses its last \(end.count) segments")
        count("lost ends of logs")
    }

    func loseFile() async throws {
        let files = await bucket.keys.filter { $0.contains("/blobs/") }.sorted()
        guard let key = files.randomElement(using: &random) else { return }
        try await loseObject(key)
        note("the bucket loses a file")
        count("lost files")
    }

    var losesSomething: Bool {
        !faults.isDisjoint(with: ["loss", "older", "empty", "ends", "files"])
    }

    func ask(_ d: Device) async throws {
        guard try await canWrite(d), try await takesPart(d) else { return }
        let store = try open(d)
        var files: Set<String> = []
        for node in try await store.nodes() {
            for version in try await store.dataVersions(of: node) {
                if case .content(let hash, _, nil) = version.content, store.blobs.contains(hash) {
                    files.insert(blobName(hash))
                }
            }
        }
        try await store.requestRepair(of: World.remote)
        d.asked = files
        note("\(d.name) is asked for a repair")
        count("repairs")
    }

    /// Until it is done
    func repair(_ d: Device) async throws {
        if losesSomething { try await ask(d) }
        for _ in 0..<10 {
            try await pass(d, .now)
            if startsLocal, !isPresent(d) { return }
            let state = try await open(d).syncState()
            if state.repair == nil || state.isFirstSyncPending { return }
            clock += 60_000
        }
        throw Impossible(what: "the repair of \(d.name) doesn't end")
    }

    func run() async throws -> [String] {
        if startsLocal { try await beginLocally() } else { for _ in 0..<2 { _ = try addDevice() } }
        for _ in 0..<45 {
            if faults.contains("keys"), random.chance(0.05) { try await syncKeys() }
            let d = devices.filter { !$0.isBusy }.randomElement(using: &random)!
            switch Double.random(in: 0..<1, using: &random) {
            case ..<0.4: try await edit(d)
            case ..<0.86:
                if faults.contains("crash"), random.chance(0.3) {
                    crashIn = .random(in: 0..<30, using: &random)
                }
                if faults.contains("repair"), random.chance(0.15) { try await ask(d) }
                isOut = faults.contains("outages") && random.chance(0.3)
                try await pass(d)
                isOut = false
                crashIn = nil
            case ..<(startsLocal ? 0.885 : 0.88): if devices.count < 4 { _ = try addDevice() }
            case ..<0.89:
                if faults.contains("gone"), devices.count > 2 {
                    close(d)
                    devices.removeAll { $0 === d }
                    stops[d.name] = nil
                    mayBeLost.formUnion(d.unsent)
                    note("\(d.name) disappears")
                    count("devices that disappear")
                }
            case ..<0.91: if !faults.isDisjoint(with: ["loss", "status"]) { try await lose() }
                if faults.contains("plant") { try await plant() }
                if !faults.isDisjoint(with: ["back", "older"]) { try await replaceBucket() }
                if faults.contains("empty"), random.chance(0.5) { try await empty() }
                if faults.contains("ends") { try await loseEnd() }
                if faults.contains("files") { try await loseFile() }
                if faults.contains("repair") { try await ask(d) }
            case ..<0.94:
                if faults.contains("copy"), devices.count < 5 { try copy(d) }
            default:
                if faults.contains("restore") { try disk(d) }
            }
        }
        isCalm = true
        note("calm")
        // A file that neither a device nor the bucket has is gone for good.
        var files: Set<String> = await bucket.keys
            .reduce(into: []) { $0.insert($1) }
        var goneFiles: Set<Int> = []
        for d in devices where isPresent(d) {
            let store = try open(d)
            for hash in versions.keys where store.blobs.contains(hash) {
                files.insert(blobName(hash))
            }
        }
        for (hash, fact) in versions where !files.contains(blobName(hash)) {
            goneFiles.insert(fact)
        }
        try await syncKeys()
        var held: Set<Int> = []
        var heldBy: [String: Set<Int>] = [:]
        for d in devices where isPresent(d) {
            heldBy[d.name] = try await facts(d)
            held.formUnion(heldBy[d.name]!)
        }
        if losesSomething {
            // What only the lost object held is gone.
            mayBeLost.formUnion(added.subtracting(held))
        }
        for d in devices { try await repair(d) }
        // Ordinary cycles bring everything that a status announces.
        for _ in 0..<3 { for d in devices { try await pass(d, .now) } }
        var early: [Set<Int>] = []
        var here: [Device] = []
        for d in devices where try await takesPart(d) { here.append(d) }
        for d in here { early.append(try await facts(d)) }
        if Set(early).count > 1 {
            late = true
            for (d, facts) in zip(here, early) { note("\(d.name) shows \(list(facts))") }
        }
        // After a day, a complete listing finds the rest.
        for round in 0..<5 {
            clock += round % 2 == 0 ? 86_400_000 : 100_000
            for d in devices {
                if random.chance(0.5) { close(d) }
                try await pass(d, .now)
            }
        }
        let new = try addDevice()
        try await syncKeys()
        for _ in 0..<2 { try await pass(new, .now) }
        var bad = self.early
        if startsLocal { bad += try await leaveOutRefused(heldBy) }
        var views: [(String, Set<Int>)] = []
        for d in devices { views.append((d.name, try await facts(d))) }
        guard devices.contains(where: { $0 === new }) else { return bad }
        let lacking = try await blobsLacking(new)
        let excused = lacking.intersection(goneFiles)
        if losesSomething, !excused.isEmpty { count("files that nobody had any more") }
        let wrong = losesSomething ? lacking.subtracting(goneFiles) : lacking
        if !wrong.isEmpty { bad.append("the bucket lacks the data \(list(wrong))") }
        for (name, view) in views {
            let gone = added.subtracting(removed).subtracting(mayBeLost).subtracting(view)
            if !gone.isEmpty { bad.append("\(name) lacks edits \(list(gone))") }
            // A removal that a disk took back needn't hold.
            var back = view.intersection(removed).subtracting(view.compactMap { nodeOf[$0] })
            if losesSomething {
                // A device can have removed a node that it only saw through its data,
                // since the bucket had lost the change that adds it. A repair brings
                // that change back, which the removal didn't name.
                let nodes = back.intersection(Set(nodes.values))
                if !nodes.isEmpty { count("removed nodes that a repair brings back") }
                back.subtract(nodes)
            }
            if !faults.contains("restore"), !back.isEmpty {
                bad.append("\(name) shows removed \(list(back))")
            }
            if view != views[0].1 { bad.append("\(name) differs from \(views[0].0)") }
        }
        return bad
    }

    /// Copies that weren't the first to be added sync nothing, and nothing of
    /// them is in the bucket. The other devices are left.
    func leaveOutRefused(_ held: [String: Set<Int>]) async throws -> [String] {
        var bad: [String] = []
        if claims.count > 1 { bad.append("\(claims.count) copies went on") }
        var here: [Device] = [], refused: [Device] = []
        for d in devices {
            if try await takesPart(d) { here.append(d) } else { refused.append(d) }
            if isPresent(d), let progress = try await open(d).historyProgress() {
                bad.append("\(d.name) hasn't joined: \(progress)")
            }
        }
        // A disk that goes back, or a device that disappears, can take the only
        // one with it that may go on.
        if here.isEmpty, faults.isDisjoint(with: ["restore", "gone"]) {
            bad.append("no device goes on")
        }
        var shown: Set<Int> = []
        for d in here { shown.formUnion(try await facts(d)) }
        for d in refused {
            if !isPresent(d) {
                if !here.isEmpty { bad.append("\(d.name) can't join") }
                continue
            }
            count("copies that are refused")
            stops[d.name] = nil
            let lost = (held[d.name] ?? []).subtracting(try await facts(d))
            if !lost.isEmpty { bad.append("the refused \(d.name) lost \(list(lost))") }
            let own = added.filter { authors[$0] == d.name }
            if !faults.contains("restore"), !own.isDisjoint(with: shown) {
                bad.append("something of the refused \(d.name) was sent")
            }
            mayBeLost.formUnion(own)
            var others: Set<Int> = []
            for other in here { others.formUnion(held[other.name] ?? []) }
            mayBeLost.formUnion((held[d.name] ?? []).subtracting(others))
            close(d)
        }
        devices = here
        // What only they removed is still there for the others.
        if !faults.contains("restore") {
            let names = Set(refused.map(\.name))
            removed = removed.filter { !removers[$0]!.isSubset(of: names) }
        }
        return bad
    }

    /// Data that a new device shows, but can't fetch
    func blobsLacking(_ d: Device) async throws -> Set<Int> {
        let store = try open(d)
        var blobs: Set<ContentHash> = []
        for node in try await store.nodes() {
            for version in try await store.dataVersions(of: node) {
                if case .content(let hash, _, nil) = version.content { blobs.insert(hash) }
            }
        }
        for hash in blobs.sorted() { try await store.want(hash) }
        _ = try await engine(of: d, store).serveWants()
        return Set(blobs.filter { !store.blobs.contains($0) }.map { versions[$0]! })
    }

    func end() {
        for d in devices { close(d) }
        try? FileManager.default.removeItem(at: root)
    }
}

/// Starts this program again with the seeded random sources, unless it has them.
func seedRandomSources() -> @convention(c) (UInt64) -> Void {
    if let seed = dlsym(UnsafeMutableRawPointer(bitPattern: -2), "seed_random_sources") {
        return unsafeBitCast(seed, to: (@convention(c) (UInt64) -> Void).self)
    }
    let program = Bundle.main.executableURL!
    let library = program.deletingLastPathComponent().appending(path: "libSeeded.dylib").path
    guard getenv("DYLD_INSERT_LIBRARIES") == nil, access(library, R_OK) == 0 else {
        fatalError("\(library) can't be loaded; build the package with swift build")
    }
    setenv("DYLD_INSERT_LIBRARIES", library, 1)
    var arguments = CommandLine.arguments.map { strdup($0) } + [nil]
    execv(program.path, &arguments)
    fatalError("the program can't start itself again: errno \(errno)")
}

let seedRandom = seedRandomSources()
let arguments = Array(CommandLine.arguments.dropFirst())
let first = UInt64(arguments.first ?? "0")!, runs = UInt64(arguments.dropFirst().first ?? "20")!
let faults = Set(arguments.dropFirst(2))
var seen: [String: Int] = [:]
var failed = 0, stopped = 0, silent = 0, late: [UInt64] = []
for seed in first..<first + runs {
    let world = try World(seed: seed, faults: faults)
    do {
        let bad = try await world.run()
        if faults.contains("trace") {
            print(world.graph.hex, world.steps.joined(separator: "\n"))
        }
        if !world.stops.isEmpty { stopped += 1 }
        if !world.stops.isEmpty, world.mayBeLost.isEmpty { world.count("runs that report, though every edit is there") }
        if world.late { late.append(seed) }
        if !bad.isEmpty {
            failed += 1
            if world.stops.isEmpty { silent += 1 }
            if world.stops.isEmpty || failed <= 2 || faults.contains("trace") {
                print("seed \(seed):", bad.joined(separator: "; "), world.stops)
            }
        }
    } catch {
        failed += 1
        print("seed \(seed): threw", error)
    }
    for (what, n) in world.seen { seen[what, default: 0] += n }
    world.end()
}
print(
    "\(runs) runs, \(failed) failed, \(silent) of them silently;",
    "\(stopped) with a device that had stopped or reported a loss")
print("\(late.count) runs in which devices differed until the complete listing", late.prefix(4))
for (what, n) in seen.sorted(by: { $0.key < $1.key }) { print("  \(n) \(what)") }
