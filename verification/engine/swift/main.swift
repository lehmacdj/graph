// Random runs of the real engine: devices with real databases share a bucket
// in memory. It uses only edits, passes of the engine and copies of the
// database's files, and compares what users see, so it doesn't depend on how
// changes are named.
//
//   EngineRuns FIRST COUNT [requests] [crash] [between] [copy] [restore]
//              [disk] [clone] [gone] [loss] [trace]
//
//   requests  requests fail, before or after they take effect
//   crash     an engine stops at a request, and a new one starts later
//   between   another device edits or syncs between two requests of a pass
//   copy      a graph directory is copied to another path
//   restore   a graph directory is replaced by an older copy
//   disk      the same, and nothing notices, since the file stays the same one
//   clone     a graph directory is copied, and nothing notices, as when a
//             whole machine is cloned
//   gone      a device disappears for good
//   loss      the bucket loses a segment or a status
//
// At the end every engine starts again without faults, and a new device joins.
// Then all show the same facts: every one that a device added or that a copy
// still held, and that no user removed who saw it. The new device can also
// fetch the data. A fact is a node or a version of a node's data.
//
// The engine recognizes a copy by the machine and the inode of the database.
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
import SQLite3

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

struct Crash: Error {}
struct Stopped: Error { var why: String }

/// The bucket as one pass sees it
final class Requests: ObjectStore, @unchecked Sendable {
    let world: World
    init(_ world: World) { self.world = world }

    private func request<T>(_ body: () async throws -> T) async throws -> T {
        try await world.beforeRequest()
        let lost = world.failsNow()
        if lost, world.random.chance(0.5) { throw Self.failure }
        let result = try await body()
        if lost { throw Self.failure }
        try await world.beforeRequest()
        return result
    }
    static let failure = ObjectStoreError.transport(
        code: URLError.networkConnectionLost.rawValue, description: "lost", request: "test")

    func put(
        _ key: String, _ content: ObjectContent, if condition: WriteCondition
    ) async throws -> WriteResult {
        try await request { try await world.bucket.put(key, content, if: condition) }
    }
    func get(_ key: String, unless known: ETag?) async throws -> ReadResult {
        try await request { try await world.bucket.get(key, unless: known) }
    }
    func get(_ key: String, range: Range<Int64>, of etag: ETag) async throws -> RangeResult {
        try await request { try await world.bucket.get(key, range: range, of: etag) }
    }
    func head(_ key: String) async throws -> ObjectInfo? {
        try await request { try await world.bucket.head(key) }
    }
    func delete(_ key: String) async throws {
        try await request { try await world.bucket.delete(key) }
    }
    func list(
        prefix: String, delimiter: String?, startAfter: String?,
        continuationToken: String?, maxKeys: Int?
    ) async throws -> ListPage {
        try await request {
            try await world.bucket.list(
                prefix: prefix, delimiter: delimiter, startAfter: startAfter,
                continuationToken: continuationToken, maxKeys: maxKeys)
        }
    }
}

final class Device {
    let name: String
    let directory: URL
    var store: LogStore?
    var engine: (uploader: Uploader, discovery: Discovery)?
    /// Edits since the last pass that ended well
    var unsent: Set<Int> = []
    var backup: URL?
    var isBusy = false
    /// As it was last printed
    var id: DeviceID?

    init(_ name: String, _ directory: URL) { (self.name, self.directory) = (name, directory) }
}

final class World: @unchecked Sendable {
    var random: Random
    let bucket = InMemoryObjectStore(pageSize: 3)
    let faults: Set<String>
    let root: URL
    let graph = GraphID.random()
    var devices: [Device] = []
    var clock: Int64 = 1_800_000_000_000
    var isCalm = false
    var crashIn: Int?
    var depth = 0
    /// Facts, by the order in which they were added
    var added: Set<Int> = [], removed: Set<Int> = [], mayBeLost: Set<Int> = []
    var nodes: [NodeID: Int] = [:], versions: [ContentHash: Int] = [:]
    /// The node of each version. A node with data exists, whoever removed it.
    var nodeOf: [Int: Int] = [:]
    var names = 0
    var seen: [String: Int] = [:]
    var stops: [String: String] = [:]
    var steps: [String] = []

    init(seed: UInt64, faults: Set<String>) throws {
        (random, self.faults) = (Random(state: seed), faults)
        seedRandom(seed)
        // temporaryDirectory ignores TMPDIR.
        let temporary = ProcessInfo.processInfo.environment["TMPDIR"]
            ?? FileManager.default.temporaryDirectory.path
        root = URL(filePath: temporary).appending(path: "engine-\(UUID())")
        try FileManager.default.createDirectory(
            at: root.appending(path: "cache"), withIntermediateDirectories: true)
    }

    func list(_ facts: Set<Int>) -> String {
        facts.sorted().map(String.init).joined(separator: ", ")
    }

    func note(_ text: String) { steps.append(String(repeating: "  ", count: depth) + text) }
    func count(_ what: String) { seen[what, default: 0] += 1 }

    var options: LogStore.Options {
        LogStore.Options(
            now: { [unowned self] in clock }, machineID: { Data(repeating: 7, count: 16) })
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

    func beforeRequest() async throws {
        if let left = crashIn, depth == 1 {
            crashIn = left - 1
            if left == 0 { throw Crash() }
        }
        guard !isCalm, depth == 1, faults.contains("between"), random.chance(0.05) else { return }
        guard let other = devices.filter({ !$0.isBusy }).randomElement(using: &random) else {
            return
        }
        count("steps in between")
        if random.chance(0.4) { try await edit(other) } else { await pass(other) }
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

    func pass(_ d: Device) async {
        depth += 1
        d.isBusy = true
        defer {
            depth -= 1
            d.isBusy = false
        }
        clock += .random(in: 0...50, using: &random)
        let sending = d.unsent
        note("\(d.name) syncs")
        do {
            let store = try open(d)
            let engine = d.engine ?? make(store)
            d.engine = engine
            guard try await ready(d, engine.uploader) else { return }
            let waiting = try await engine.uploader.sendWaitingChanges()
            for (id, why) in waiting {
                if case .differs = why {
                    throw Stopped(why: "waiting changes of \(id.hex.prefix(4)) differ")
                }
                count("waits: \(why)".components(separatedBy: "(")[0])
            }
            let report = try await engine.discovery.run(
                ownStatus: await engine.uploader.statusETag
            ) { _ in
                guard try await self.ready(d, engine.uploader) else {
                    throw Stopped(why: "own status")
                }
            }
            for id in report.diverged.keys {
                stops["\(d.name) reads \(id.hex.prefix(4))"] = "diverged"
                count("diverged")
            }
            _ = try await store.recordCut()
            stops["\(d.name) reads"] = report.missing.isEmpty ? nil : "changes are missing"
            switch try await engine.uploader.upload() {
            case .done:
                d.unsent.subtract(sending)
                let id = try await store.deviceID()
                if id != d.id { note("\(d.name) is device \(id.hex)") }
                d.id = id
                stops[d.name] = nil
                note("\(d.name) is done")
            case let other:
                let notices = try await store.notices().joined(separator: "; ")
                throw Stopped(why: "upload \(other): \(notices)")
            }
        } catch is Crash {
            note("\(d.name) crashes")
            count("crashes")
            (d.engine, d.store) = (nil, nil)
        } catch let stopped as Stopped {
            note("\(d.name) stops: \(stopped.why)")
            count("stopped")
            stops[d.name] = stopped.why
        } catch {
            note("\(d.name) fails: \(error)")
            count(error is ObjectStoreError ? "passes that failed" : "other error: \(error)")
        }
    }

    func ready(_ d: Device, _ uploader: Uploader) async throws -> Bool {
        let state = try await uploader.check()
        if state != .ready { throw Stopped(why: "check \(state)") }
        return true
    }

    var remote: RemoteGraph {
        RemoteGraph(
            store: Requests(self), prefix: "",
            keys: GraphKeys(graph: graph, key: GraphKey(bytes: Data(repeating: 1, count: 32))!),
            retries: RetryPolicy(attempts: 3) { _ in })
    }

    func make(_ store: LogStore) -> (uploader: Uploader, discovery: Discovery) {
        let cache = root.appending(path: "cache")
        var options = Discovery.Options(cache: cache)
        options.pause = {}
        options.retiredInterval = .zero
        return (
            Uploader(
                remote: remote, store: store,
                options: .init(name: "device", program: "test", cache: cache)),
            Discovery(remote: remote, store: store, options: options)
        )
    }

    /// Closes the database, so that its files are complete.
    func close(_ d: Device) { (d.engine, d.store) = (nil, nil) }

    /// Writes this file's inode into the copy marker.
    func hideCopy(_ directory: URL) throws {
        let path = directory.appending(path: LogStore.databaseFileName).path
        var info = stat()
        guard stat(path, &info) == 0 else { throw Stopped(why: "no database") }
        let marker = String(repeating: "07", count: 16) + String(format: "%016llx", info.st_ino)
        var db: OpaquePointer?
        defer { sqlite3_close(db) }
        let sql = "UPDATE meta SET value = x'\(marker)' WHERE key = 'copy_marker'"
        guard sqlite3_open(path, &db) == SQLITE_OK,
            sqlite3_exec(db, sql, nil, nil, nil) == SQLITE_OK, sqlite3_changes(db) == 1
        else { throw Stopped(why: "the marker can't be written") }
    }

    func copy(_ d: Device, hidden: Bool) async throws {
        close(d)
        let to = newDevice()
        try FileManager.default.copyItem(at: d.directory, to: to.directory)
        if hidden { try hideCopy(to.directory) }
        to.unsent = d.unsent
        devices.append(to)
        note("\(to.name) is a \(hidden ? "clone" : "copy") of \(d.name)")
        count(hidden ? "clones" : "copies")
    }

    func disk(_ d: Device, hidden: Bool) async throws {
        close(d)
        if let backup = d.backup, random.chance(0.5) {
            try FileManager.default.removeItem(at: d.directory)
            try FileManager.default.copyItem(at: backup, to: d.directory)
            if hidden { try hideCopy(d.directory) }
            mayBeLost.formUnion(d.unsent)
            d.unsent = []
            note("\(d.name) goes back\(hidden ? "" : ", as a new file")")
            count(hidden ? "disks that went back" : "restored directories")
        } else {
            let to = root.appending(path: "backup-\(UUID())")
            try FileManager.default.copyItem(at: d.directory, to: to)
            d.backup = to
            note("backup of \(d.name)")
        }
    }

    func lose() async throws {
        let kind = random.chance(0.7) ? "/ops/" : "/devices/"
        let keys = await bucket.keys.filter { $0.contains(kind) }
        guard let key = keys.randomElement(using: &random) else { return }
        try await bucket.delete(key)
        note("the bucket loses \(key.split(separator: "/").suffix(2).joined(separator: "/"))")
        count("lost objects")
    }

    /// Today only the engine's check of its own uploads repairs the bucket.
    /// Call the repair on request here once there is one.
    func repair(_ d: Device) async {
        close(d)
        await pass(d)
    }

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
                await pass(d)
                crashIn = nil
            case ..<0.88: if devices.count < 4 { _ = try addDevice() }
            case ..<0.89:
                if faults.contains("gone"), devices.count > 2 {
                    close(d)
                    devices.removeAll { $0 === d }
                    mayBeLost.formUnion(d.unsent)
                    note("\(d.name) disappears")
                    count("devices that disappear")
                }
            case ..<0.91: if faults.contains("loss") { try await lose() }
            case ..<0.94:
                let hidden = ["copy", "clone"].filter(faults.contains).randomElement(using: &random)
                if let hidden, devices.count < 5 { try await copy(d, hidden: hidden == "clone") }
            default:
                let hidden = ["restore", "disk"].filter(faults.contains).randomElement(using: &random)
                if let hidden { try await disk(d, hidden: hidden == "disk") }
            }
        }
        isCalm = true
        note("calm")
        var held: Set<Int> = []
        for d in devices { held.formUnion(try await facts(d)) }
        if faults.contains("loss") {
            // What only the lost object held is gone.
            mayBeLost.formUnion(added.subtracting(held))
        }
        for d in devices { await repair(d) }
        // An engine that starts again checks everything.
        for _ in 0..<5 {
            for d in devices {
                clock += 100_000
                if random.chance(0.5) { close(d) }
                await pass(d)
            }
        }
        let new = try addDevice()
        for _ in 0..<2 { await pass(new) }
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
            if faults.isDisjoint(with: ["disk", "restore"]), !back.isEmpty {
                bad.append("\(name) shows removed \(list(back))")
            }
            if view != views[0].1 { bad.append("\(name) differs from \(views[0].0)") }
        }
        return bad
    }

    /// Data that a new device shows, but can't fetch
    func blobsLacking(_ d: Device) async throws -> Set<Int> {
        let store = try open(d)
        let blobs = try await store.blobsOfVersions()
        for hash in blobs { try await store.want(hash) }
        _ = try await BlobTransfers(
            remote: remote, store: store, cache: root.appending(path: "cache")
        ).serveWants()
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
var failed = 0, stopped = 0, silent = 0
for seed in first..<first + runs {
    let world = try World(seed: seed, faults: faults)
    do {
        let bad = try await world.run()
        if faults.contains("trace") {
            print(world.graph.hex, world.steps.joined(separator: "\n"))
        }
        if !world.stops.isEmpty { stopped += 1 }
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
for (what, n) in seen.sorted(by: { $0.key < $1.key }) { print("  \(n) \(what)") }
