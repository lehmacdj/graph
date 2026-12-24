// Random runs of the real engine: devices with real databases share a bucket
// in memory. It uses only edits, cycles of the engine and copies of the
// database's files, and compares what users see, so it doesn't depend on how
// changes are named.
//
//   EngineRuns FIRST COUNT [requests] [crash] [between] [copy] [restore]
//              [gone] [status] [plant] [back] [older] [loss]
//              [trace]
//
//   requests  requests fail, before or after they take effect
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
//   loss      the bucket loses a segment or one of these
//
// At the end every engine starts again without faults, and a new device joins.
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
    static let firstTime: Int64 = 1_800_000_000_000
    var clock = World.firstTime
    var isCalm = false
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
    var seen: [String: Int] = [:]
    var stops: [String: String] = [:]
    /// Whether devices differed until the complete listing
    var late = false
    var steps: [String] = []

    init(seed: UInt64, faults: Set<String>) throws {
        (random, self.faults) = (Random(state: seed), faults)
        seedRandom(seed)
        keys = InMemoryGraphKeyStore(
            GraphKeys(graph: graph, key: GraphKey(bytes: Data(repeating: 1, count: 32))!))
        // temporaryDirectory ignores TMPDIR.
        let temporary = ProcessInfo.processInfo.environment["TMPDIR"]
            ?? FileManager.default.temporaryDirectory.path
        root = URL(filePath: temporary).appending(path: "engine-\(UUID())")
        try FileManager.default.createDirectory(at: root, withIntermediateDirectories: true)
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
                at: d.directory, mode: .synced, graph: graph, options: options)
        d.store = store
        return store
    }

    func newDevice() -> Device {
        defer { names += 1 }
        return Device("d\(names)", root.appending(path: "d\(names)"))
    }

    func addDevice() throws -> Device {
        let d = newDevice()
        devices.append(d)
        note("\(d.name) joins")
        _ = try open(d)
        return d
    }

    // MARK: Requests

    func failsNow() -> Bool {
        guard !isCalm, faults.contains("requests"), random.chance(0.04) else { return false }
        count("failed requests")
        return true
    }

    func beforeRequest(_ key: String) async throws {
        if let left = crashIn, depth == 1 {
            crashIn = left - 1
            if left == 0 {
                // The program ends here: what waits for this request never goes on.
                crash()
                await withUnsafeContinuation { (_: UnsafeContinuation<Void, Never>) in }
            }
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
            removed.formUnion(gone)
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
            removed.formUnion(gone)
            added.insert(fact)
            d.unsent.insert(fact)
            note("\(d.name) writes data \(fact) over \(list(gone))")
            count(size == 0 ? "data" : "blobs")
        default:
            nodes[try await store.write { try $0.createNode() }] = fact
            added.insert(fact)
            d.unsent.insert(fact)
            note("\(d.name) adds node \(fact)")
        }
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
        let store = try open(d)
        let engine = try await engine(of: d, store)
        guard let cycle = try await cycle(engine, occasion) else {
            note("\(d.name) crashes")
            count("crashes")
            // The old program keeps its lock here, so go on with its files.
            let to = root.appending(path: "after-crash-\(UUID())")
            try FileManager.default.copyItem(at: d.directory, to: to)
            (d.engine, d.store, d.directory) = (nil, nil, to)
            return
        }
        let left = try await store.unsentChanges().count
        if left == 0 { d.unsent.subtract(sending) }
        let notices = try await store.notices().filter { !$0.contains("a copy of this") }
        stops[d.name] = notices.isEmpty ? nil : notices.joined(separator: "; ")
        if cycle.state != .syncing { stops[d.name, default: ""] += " is \(cycle.state)" }
        if let error = cycle.error {
            count(error.contains("lost") ? "cycles that failed" : "other error: \(error.replacing(#/[0-9a-f]{16,}/#, with: "…").prefix(90))")
            if isCalm { stops[d.name, default: ""] += " \(error)" }
        }
        let device = try await store.deviceID().hex.prefix(4)
        note("\(d.name) (\(device)) sent \(cycle.sent), \(left) left"
            + (cycle.error.map { ", error: \($0)" } ?? "")
            + (stops[d.name].map { ", says: \($0)" } ?? ""))
    }

    /// Nil if the engine crashed.
    func cycle(
        _ engine: SyncEngine, _ occasion: SyncEngine.Occasion
    ) async throws -> SyncEngine.Cycle? {
        guard depth == 1 else { return try await engine.completeCycle(occasion) }
        defer { (crash, beside) = ({}, nil) }
        return try await withCheckedThrowingContinuation { continuation in
            crash = { continuation.resume(returning: nil) }
            Task {
                do {
                    continuation.resume(returning: try await self.steps(engine, occasion))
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
            store: store, lock: lock, bucket: Requests(self), prefix: "", keys: keys,
            options: options)
        d.engine = engine
        return engine
    }

    struct Impossible: Error { var what: String }

    /// Closes the database, so that its files are complete.
    func close(_ d: Device) { (d.engine, d.store) = (nil, nil) }

    func copy(_ d: Device) throws {
        close(d)
        let to = newDevice()
        try FileManager.default.copyItem(at: d.directory, to: to.directory)
        to.unsent = d.unsent
        devices.append(to)
        note("\(to.name) is a copy of \(d.name)")
        count("copies")
    }

    func disk(_ d: Device) throws {
        close(d)
        if let backup = d.backup, random.chance(0.5) {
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
        for key in await bucket.keys where key.contains(part) { try await bucket.delete(key) }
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

    /// The engine has no repair yet. Ask for it here once there is one.
    func repair(_ d: Device) async throws { try await pass(d, .now) }

    func run() async throws -> [String] {
        for _ in 0..<2 { _ = try addDevice() }
        for _ in 0..<45 {
            let d = devices.filter { !$0.isBusy }.randomElement(using: &random)!
            switch Double.random(in: 0..<1, using: &random) {
            case ..<0.4: try await edit(d)
            case ..<0.86:
                if faults.contains("crash"), random.chance(0.3) {
                    crashIn = .random(in: 0..<30, using: &random)
                }
                try await pass(d)
                crashIn = nil
            case ..<0.88: if devices.count < 4 { _ = try addDevice() }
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
            case ..<0.94:
                if faults.contains("copy"), devices.count < 5 { try copy(d) }
            default:
                if faults.contains("restore") { try disk(d) }
            }
        }
        isCalm = true
        note("calm")
        var held: Set<Int> = []
        for d in devices { held.formUnion(try await facts(d)) }
        if !faults.isDisjoint(with: ["loss", "older"]) {
            // What only the lost object held is gone.
            mayBeLost.formUnion(added.subtracting(held))
        }
        for d in devices { try await repair(d) }
        // Ordinary cycles bring everything that a status announces.
        for _ in 0..<3 { for d in devices { try await pass(d, .now) } }
        var early: [Set<Int>] = []
        for d in devices { early.append(try await facts(d)) }
        if Set(early).count > 1 {
            late = true
            for (d, facts) in zip(devices, early) { note("\(d.name) shows \(list(facts))") }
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
        for _ in 0..<2 { try await pass(new, .now) }
        var bad: [String] = []
        var views: [(String, Set<Int>)] = []
        for d in devices { views.append((d.name, try await facts(d))) }
        let lacking = try await blobsLacking(new)
        if !lacking.isEmpty { bad.append("the bucket lacks the data \(list(lacking))") }
        for (name, view) in views {
            let gone = added.subtracting(removed).subtracting(mayBeLost).subtracting(view)
            if !gone.isEmpty { bad.append("\(name) lacks edits \(list(gone))") }
            // A removal that a disk took back needn't hold.
            let back = view.intersection(removed).subtracting(view.compactMap { nodeOf[$0] })
            if !faults.contains("restore"), !back.isEmpty {
                bad.append("\(name) shows removed \(list(back))")
            }
            if view != views[0].1 { bad.append("\(name) differs from \(views[0].0)") }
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
