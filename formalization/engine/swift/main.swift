// Random runs of the real engine: devices with real databases share a bucket
// in memory. It uses only edits, cycles of the engine and copies of the
// database's files, and compares what users see, so it doesn't depend on how
// changes are named.
//
//   EngineRuns FIRST COUNT [requests] [outages] [crash] [between] [copy] [restore]
//              [gone] [status] [plant] [back] [older] [empty]
//              [loss] [ends] [files] [repair] [first] [keys] [merge] [retire] [pause]
//              [edges] [same] [move] [clocks] [rebuild]
//              [drift] [hidden] [merged] [many] [parallel] [stopped] [unstored]
//              [joining] [threads] [kills] [damage] [trace]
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
//             Not with merge or move, whose devices begin with another graph
//             or bucket.
//   keys      with first: each device has a Keychain of its own, and keys
//             arrive later
//   merge     some devices begin with a graph of their own in another bucket.
//             Each merges into the first graph at some time, and all at the end.
//   retire    devices retire each other or themselves, and rejoin. One that
//             retired itself with nothing unsent can be erased.
//   pause     the user pauses a graph, and resumes it
//   edges     devices also add edges between nodes
//   same      with merge: both graphs are in one bucket
//   move      the devices begin in another bucket, and each moves at some time
//   clocks    a device's clock is set, right or up to ten years off
//   rebuild   a device makes its tables again from the changes that it holds
//   drift     instead of `clocks`: clocks are up to half a minute off, and some
//             are years off. An edit is then dated after everything that its
//             device has read, except what is far ahead of its clock.
//   hidden    with retire, without crash and copy: a file is away when its change
//             is sent, and then there again, but at first it can't be read
//   merged    a later program writes segments that hold the changes of several
//             others, deletes some or all of those, now or later, and puts
//             objects under merged/. Without loss, nobody may report one.
//   parallel  an engine reads up to eight segments at once, and their answers
//             come in any order.
//   many      a device sends many segments in a row
//   stopped   a cycle is cancelled at a request
//   unstored  during some cycles, a database refuses some or all segments, as
//             if its disk was full
//   kills     devices keep every file. Between any two steps on a graph's files, a
//             program can be killed and the power fail, which is tried with copies.
//   damage    once or twice, a device's database is damaged: a row, an index beside its
//             table, a page, the end of the WAL or a file of data. Changes that its
//             log still holds must reach the others, or the device must say something.
//             What else goes wrong without a word is counted, not a failure.
//             DAMAGE="a state" in the environment damages only such rows or indexes.
//   lost      with damage, and instead of its kinds: the log of a device loses changes before
//             and during rebuilds that are killed after any of their transactions.
//   joining   devices that come later join as with ge sync join, and can't be
//             written until they have read everything. With restore, a backup is
//             often one that was made before that, also while a move waits.
//             Not with first, where every device does.
//   threads   tasks and stores run on several threads, so a seed doesn't repeat its run
//
// At the end the faults stop. If the bucket lost something, every device is
// asked for a repair. Then all sync, some start again, and a new device joins.
// With retire, commands that ask are killed, wait while the computer sleeps, or run
// twice. No device may retire or rejoin unless one of them still waits for it.
// Then all show the same facts: every one that a device added or that a copy
// still held, and that no user removed who saw it. The new device can also
// fetch the data. A fact is a node or a version of a node's data.
//
// Build and run it in this directory. A sandbox may keep the engine from
// creating files for sealed blobs, and then uploads are blocked.
//
//   swift build -c release
//   .build/release/EngineRuns 0 100 requests crash between copy restore
//
// `swift run` doesn't build the library that the program is started with.
//
// A seed repeats its run exactly, but for the names of its folders: the program's
// random numbers come from it, sets have the same order each time, and one thread
// runs all tasks. Use this by default, and always to compare two versions or to look
// into a failure. It doesn't show what only happens if two threads work at the same
// moment, so give a share of the long runs `threads`.
import Foundation
import GraphEncryption
import GraphLog
import GraphLogStore
import GraphStore
import GraphSync
import CSQLite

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

/// One at a time, and the next is any that waits
final class Turn: @unchecked Sendable {
    private let lock = NSLock()
    private var isTaken = false
    private var waiting: [UnsafeContinuation<Void, Never>] = []

    func take() async {
        await withUnsafeContinuation { one in
            lock.withLock {
                if isTaken { return waiting.append(one) }
                isTaken = true
                one.resume()
            }
        }
    }

    /// Returns whether one goes before another that has waited longer.
    func give() -> Bool {
        lock.withLock {
            guard !waiting.isEmpty else {
                isTaken = false
                return false
            }
            let next = Int.random(in: 0..<waiting.count)
            waiting.remove(at: next).resume()
            return next > 0
        }
    }
}

/// The bucket as the engines see it
final class Requests: ObjectStore, @unchecked Sendable {
    let world: World, bucket: InMemoryObjectStore
    /// The segments that an engine reads at once are answered one after another,
    /// since what happens beside a request isn't made for more.
    let turn = Turn()
    /// Whether the program was killed at one of its requests
    var isDead = false
    init(_ world: World, _ bucket: InMemoryObjectStore) {
        (self.world, self.bucket) = (world, bucket)
    }

    private func request<T>(_ key: String, _ body: () async throws -> T) async throws -> T {
        let isOneOfMany = world.isParallel && key.hasSuffix(".seg")
        if isOneOfMany {
            // Others can ask before the first is answered.
            await Task.yield()
            await turn.take()
        }
        defer {
            if isOneOfMany, turn.give() { world.count("segments answered out of turn") }
        }
        try Task.checkCancellation()
        try await world.beforeRequest(key, of: self)
        let lost = world.failsNow() || world.failsFiles && key.contains("/blobs/")
        let log = key.contains("/blobs")
        if lost, world.random.chance(0.5) {
            if log { world.note("REQ \(key.suffix(12)) failed before") }
            throw Self.failure
        }
        let result = try await body()
        if log { world.note("REQ \(key.suffix(12)) \("\(result)".prefix(90)) lost: \(lost)") }
        if lost { throw Self.failure }
        try await world.beforeRequest(key, of: self)
        return result
    }
    static let failure = ObjectStoreError.transport(
        code: URLError.networkConnectionLost.rawValue, description: "lost", request: "test")

    func put(
        _ key: String, _ content: ObjectContent, if condition: WriteCondition,
        onProgress: @escaping @Sendable (Int64) -> Void
    ) async throws -> WriteResult {
        try await request(key) {
            try await bucket.put(key, content, if: condition, onProgress: onProgress)
        }
    }
    func get(_ key: String, unless known: ETag?, limit: Int64?) async throws -> ReadResult {
        try await request(key) { try await bucket.get(key, unless: known, limit: limit) }
    }
    func get(_ key: String, range: Range<Int64>, of etag: ETag) async throws -> RangeResult {
        try await request(key) { try await bucket.get(key, range: range, of: etag) }
    }
    func head(_ key: String) async throws -> ObjectInfo? {
        try await request(key) { try await bucket.head(key) }
    }
    func delete(_ key: String) async throws {
        try await request(key) { try await bucket.delete(key) }
    }
    func list(
        prefix: String, delimiter: String?, startAfter: String?,
        continuationToken: String?, maxKeys: Int?
    ) async throws -> ListPage {
        try await request(prefix) {
            try await bucket.list(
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
    /// Removals since then
    var unsentRemovals: Set<Int> = []
    var backup: URL?
    /// Whether that was made during a join or a rebuild
    var isBackupPartial = false
    /// What it showed before the rebuild during which that was made
    var backupOwed: Set<Int>?
    var isBusy = false
    /// Nil if all devices share one
    var keys: InMemoryGraphKeyStore?
    /// After a request for a repair, the names of the files that the device then
    /// had, without those that the bucket has lost since
    var asked: Set<String>?
    /// Which add it comes from, or nil if it joined
    var add: Int?
    var hasJoined = false
    /// What its place had when it began to join, or what it showed before a rebuild. It may
    /// not count as complete without that.
    var owed: Set<Int> = []

    /// Its configuration entry, which outlives a crash
    var entry: ConfiguredGraph
    /// Where it was asked for a repair
    var askedAt: String?
    /// Whether it begins in the graph or bucket that it leaves later
    var beginsOld = false
    /// How far its clock is ahead, in milliseconds
    var offset: Int64 = 0
    /// What was damaged in its database
    var damage: [String] = []
    /// The changes that its log still held after that, and those that it made since
    var owes: Set<String> = []
    /// The database's file at some time before
    var olderFile: Data?
    /// Whether its last rebuild ended, after which nothing was damaged (LostChanges.swift)
    var isMended = false
    /// Whether its log lost a change since a rebuild last gave some up
    var namedLoss = false
    /// Whether it was used after a rebuild that was refused, when lost numbers are given again
    var wasRefused = false
    /// A file that is elsewhere, or there but can't be read
    var hidden: (hash: ContentHash, file: URL, away: URL?)?

    init(_ name: String, _ directory: URL, _ entry: ConfiguredGraph) {
        (self.name, self.directory, self.entry) = (name, directory, entry)
    }
}

/// The entry of a device, as programs change it. A program can stop beside each write.
final class Entry: GraphEntry, @unchecked Sendable {
    let world: World, device: Device
    /// Whether the change comes from the program that runs the engine, which goes on then
    let isOwn: Bool
    init(_ world: World, _ device: Device, isOwn: Bool = false) {
        (self.world, self.device, self.isOwn) = (world, device, isOwn)
    }

    func read() -> ConfiguredGraph? { device.entry }

    func change<T: Sendable>(
        _ body: @Sendable (inout ConfiguredGraph?) async throws -> T
    ) async throws -> T {
        try await world.beforeRequest("entry")
        var entry = Optional(device.entry)
        let result = try await body(&entry)
        if device.entry.origin != nil, entry?.origin == nil, world.failsNow(0.3) {
            throw POSIXError(.ENOSPC)
        }
        if let entry { device.entry = entry }
        if isOwn { return result }
        // The service can end its engine well, which sends what it can.
        if device.entry.isStopped, world.random.chance(0.5) { await device.engine?.stop() }
        device.engine = nil
        try await world.beforeRequest("entry")
        return result
    }

    func flush() async throws {
        try await world.beforeRequest("entry")
        if world.failsNow(0.1) { throw POSIXError(.EIO) }
    }
}

final class World: @unchecked Sendable {
    var random: Random
    let bucket = InMemoryObjectStore(pageSize: 3)
    let faults: Set<String>
    let root: URL
    let graph: GraphID
    let keys: InMemoryGraphKeyStore
    let start = ContinuousClock.now
    var devices: [Device] = []
    static let newOptions = RemoteOptions(endpoint: "test", bucket: "test", prefix: "")
    static let isSame = CommandLine.arguments.contains("same")
    static let hasThreads = CommandLine.arguments.contains("threads")
    static let oldOptions = isSame
        ? newOptions : RemoteOptions(endpoint: "test", bucket: "old", prefix: "")
    static let remote = newOptions.remote
    /// What some devices begin with, if they merge or move
    let oldBucket = InMemoryObjectStore(pageSize: 3)
    let oldGraph: GraphID
    /// What each bucket has had, in runs with two
    var sentTo: [String: Set<Int>] = [:]
    static let firstTime: Int64 = 1_800_000_000_000
    var clock = World.firstTime
    var isCalm = false
    var isOut = false
    var crashIn: Int?
    var crash: () -> Void = {}
    /// As those for a crash, but for a cycle that is cancelled
    var stopIn: Int?
    var stop: (() -> Void)?
    var wasStopped = false
    var isParallel: Bool { faults.contains("parallel") }
    /// The engine in a cycle beside which it may upload files
    var beside: SyncEngine?
    var depth = 0
    /// Facts, by the order in which they were added
    var added: Set<Int> = [], removed: Set<Int> = [], mayBeLost: Set<Int> = []
    var nodes: [NodeID: Int] = [:], versions: [ContentHash: Int] = [:]
    /// The node of each version. A node with data exists, whoever removed it.
    var nodeOf: [Int: Int] = [:]
    /// Each is added once, so nobody shows one whose add it hasn't read.
    var edges: [LogEdge: Int] = [:]
    var names = 0
    /// What was damaged and how that ended (Damage.swift)
    /// The kind of damage that is wanted, and whether the next edit is large (LostChanges.swift)
    var wanted: String?, makesLarge = false
    var damages = 0, thrown: [String: String] = [:], stepping: Device?
    /// Damaged devices that were erased, since nothing seemed unsent, with what their logs held
    var erased: [(Device, Set<String>)] = []
    /// Why a device couldn't be added, or join, the last time
    var refusals: [String: String] = [:]
    /// Failures that damage doesn't excuse
    var leftBehind: [String] = []
    /// Each edit of a user by the id of its change
    var made: [String: Edit] = [:]
    var adds = 0
    /// The adds whose devices may go on
    var claims: Set<Int> = []
    /// Edits that were in the bucket after some cycle
    var sent: Set<Int> = []
    /// Joins and repairs that ended too early
    var early: [String] = []
    /// Which device wrote each fact, unless the device was copied since
    var authors: [Int: String] = [:]
    /// The device that wrote each fact, and the copies of a device that had it
    var origins: [Int: Set<String>] = [:]
    /// What a device that syncs has shown
    var everShown: Set<Int> = []
    var retiredIDs: Set<DeviceID> = []
    var asks: [Ask: [Int64]] = [:]
    /// The ids that a device was seen to have
    var ids: [String: Set<DeviceID>] = [:]
    /// The nodes that somebody removed who had read a change that adds them
    var sawAdd: Set<Int> = []
    /// Which devices removed each fact, or are copies of one that had
    var removers: [Int: Set<String>] = [:]
    var startsLocal: Bool { faults.contains("first") }
    var joins: Bool { faults.contains("joining") }
    var seen: [String: Int] = [:]
    var stops: [String: String] = [:]
    /// Whether devices differed until the complete listing
    var late = false
    var steps: [String] = []

    init(seed: UInt64, faults: Set<String>) throws {
        (random, self.faults) = (Random(state: seed), faults)
        // Before the first id is drawn, so that a seed does the same after any other
        seedRandom(seed)
        graph = .random()
        oldGraph = faults.contains("merge") ? GraphID.random() : graph
        keys = faults.contains("merge")
            ? InMemoryGraphKeyStore(World.keys(graph), World.keys(oldGraph))
            : InMemoryGraphKeyStore(World.keys(graph))
        // temporaryDirectory ignores TMPDIR.
        let temporary = ProcessInfo.processInfo.environment["TMPDIR"]
            ?? FileManager.default.temporaryDirectory.path
        root = URL(filePath: temporary).appending(path: "engine-\(UUID())")
        try FileManager.default.createDirectory(at: root, withIntermediateDirectories: true)
        if faults.contains("kills") { try watchFiles(seed: seed) }
    }

    static func keys(_ graph: GraphID) -> GraphKeys {
        GraphKeys(graph: graph, key: GraphKey(bytes: Data(repeating: 1, count: 32))!)
    }

    func blobName(_ hash: ContentHash, in graph: GraphID? = nil) -> String {
        let graph = graph ?? self.graph
        return "\(graph.hex)/\(ObjectName.blob(World.keys(graph).blobTag(hash)).path)"
    }

    func list(_ facts: Set<Int>) -> String {
        facts.sorted().map(String.init).joined(separator: ", ")
    }

    func note(_ text: String) { steps.append(String(repeating: "  ", count: depth) + text) }
    func count(_ what: String) { seen[what, default: 0] += 1 }

    func options(_ d: Device) -> LogStore.Options {
        // The computer's zone would change the ids, and with them the run.
        LogStore.Options(
            now: { [unowned self] in clock + d.offset }, zone: { _ in 60 }, program: "test")
    }

    // MARK: Wrong clocks

    static let year: Int64 = 365 * 86_400_000

    func setClock(_ d: Device) {
        let far = 10 * World.year, near: Int64 = 300_000
        switch Double.random(in: 0..<1, using: &random) {
        case ..<0.4: d.offset = 0
        case ..<0.7: d.offset = .random(in: -near...near, using: &random)
        default: d.offset = .random(in: -far...far, using: &random)
        }
        note("\(d.name)'s clock is \(d.offset) ms ahead")
        count("clocks set")
    }

    /// The newest change must have a time that its device's clock allows.
    func checkTime(_ d: Device) {
        let times = rows(d, "SELECT hlc_wall, n FROM change ORDER BY n DESC LIMIT 1")
            .dropFirst().dropLast().split(separator: " ")
        guard times.count == 2, let wall = Int64(times[0]) else { return }
        let ahead = wall - (clock + d.offset)
        if !(0...60_001).contains(ahead) { early.append("\(d.name) wrote \(ahead) ms ahead") }
        if let last = lastWritten[d.name], last.n < Int64(times[1])!, wall < last.wall {
            count("edits dated before the device's edit before")
        }
        lastWritten[d.name] = (Int64(times[1])!, wall)
    }
    var lastWritten: [String: (n: Int64, wall: Int64)] = [:]
    var lastRemoved: Set<Int> = []

    /// Nothing that the device has read may be as new as its newest change, unless
    /// the writer's clock was a year ahead of this one.
    func checkOrder(_ d: Device) {
        let newer = rows(
            d,
            """
            SELECT lower(substr(hex(a.id),1,8)) FROM change a,
              (SELECT * FROM change ORDER BY n DESC LIMIT 1) b
            WHERE a.n <> b.n AND a.state <> 0 AND a.hlc_wall < \(clock + d.offset + World.year / 2)
              AND (a.hlc_wall, a.hlc_counter) >= (b.hlc_wall, b.hlc_counter)
            """)
        if newer != "[]" { early.append("\(d.name) dated an edit before \(newer), which it had") }
        count("edits whose date was compared")
    }

    // MARK: Files that are away

    func hide(_ hash: ContentHash, _ d: Device, _ store: LogStore) throws {
        let away = root.appending(path: "away-\(UUID())"), file = store.blobs.url(for: hash)
        try FileManager.default.moveItem(at: file, to: away)
        d.hidden = (hash, file, away)
        note("the file of \(versions[hash]!) is away from \(d.name)")
    }

    /// First it is there again, and later it can be read too.
    func bringBack(_ d: Device) async throws {
        guard let hidden = d.hidden else { return }
        if let away = hidden.away {
            // The change must have gone without it.
            let missing = try await open(d).missingFiles()
            guard isCalm || missing.contains(hidden.hash) else { return }
            try FileManager.default.moveItem(at: away, to: hidden.file)
            chmod(hidden.file.path, 0)
            d.hidden!.away = nil
            note("the file of \(versions[hidden.hash]!) is there again, but can't be read")
            count("files that can't be read")
            if !isCalm { return }
        }
        // Until then there is time to retire.
        guard isCalm || random.chance(0.2) else { return }
        chmod(hidden.file.path, 0o644)
        d.hidden = nil
        note("the file of \(versions[hidden.hash]!) can be read again")
    }

    /// The tables without local numbers. Two devices with the same changes agree.
    func tables(_ d: Device) -> [String] {
        let id = "(SELECT hex(id) FROM change c WHERE c.n = t.change), t.idx"
        return [
            "SELECT \(id), s, l, o FROM edge t ORDER BY 1, 2",
            "SELECT \(id), n FROM node t ORDER BY 1, 2",
            "SELECT \(id), n, hex(hash), size, hex(inline) FROM data t ORDER BY 1, 2",
            "SELECT * FROM node_time ORDER BY 1",
            "SELECT \(id) FROM tombstone t ORDER BY 1, 2",
        ].map { rows(d, $0) }
    }

    func rebuild(_ d: Device) async throws {
        guard try await canWrite(d), try await takesPart(d) else { return }
        let store = try open(d), before = tables(d)
        try await store.rebuildFromLog()
        if tables(d) != before {
            let parts = zip(["edge", "node", "data", "node_time", "tombstone"],
                            zip(before, tables(d))).filter { $0.1.0 != $0.1.1 }.map(\.0)
            early.append("a rebuild of \(d.name) changed \(parts)")
        }
        note("\(d.name) is rebuilt")
        count("rebuilds")
    }

    func open(_ d: Device) throws -> LogStore {
        if let store = d.store { return store }
        let store = LogStore.isGraph(d.directory)
            ? try LogStore(at: d.directory, options: options(d))
            : try LogStore.create(
                at: d.directory, mode: .synced,
                graph: d.beginsOld ? oldGraph : graph,
                remote: d.entry.remote.remote,
                options: options(d))
        d.store = store
        return store
    }

    func newDevice() -> Device {
        defer { names += 1 }
        let d = Device(
            "d\(names)", root.appending(path: "d\(names)"),
            ConfiguredGraph(graph, remote: World.newOptions))
        if faults.contains("keys") { d.keys = InMemoryGraphKeyStore() }
        if faults.contains("drift") {
            d.offset = .random(in: -30_000...30_000, using: &random)
            if random.chance(0.25) { d.offset += random.chance(0.7) ? World.year : -World.year }
        }
        return d
    }

    /// Two copies of a local graph
    func beginLocally() async throws {
        let d = newDevice()
        d.store = try LogStore.create(at: d.directory, graph: graph, options: options(d))
        devices.append(d)
        for _ in 0..<Int.random(in: 0..<5, using: &random) { try await edit(d) }
        try copy(d)
    }

    /// Nil if it can't join now
    @discardableResult func addDevice() async throws -> Device? {
        let d = newDevice()
        if leaves, !isCalm {
            // At the beginning, two are in each graph that there is.
            let old = devices.count < 2
                || devices.count > (joins && !merges ? 1 : 3) && random.chance(0.5)
            if old {
                d.entry = ConfiguredGraph(oldGraph, remote: World.oldOptions)
                d.beginsOld = true
            }
        }
        if joins {
            // Somebody has to begin the graph.
            let has = await bucket(d.entry.remote.remote).keys
                .contains { $0.hasPrefix(d.entry.graph.hex) }
            if has, try await !join(d) { return nil }
        }
        devices.append(d)
        note("\(d.name) joins\(d.beginsOld ? " the old bucket" : "")")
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
        guard startsLocal || joins || !faults.isDisjoint(with: ["rebuild", "lost"])
        else { return true }
        guard isPresent(d) else { return false }
        return try await open(d).syncState().maintenance == nil
    }

    /// Joins the graph that the device's entry names. False if it can't now.
    func join(_ d: Device) async throws -> Bool {
        depth += 1
        defer { depth -= 1 }
        let (graph, remote) = (d.entry.graph, d.entry.remote.remote)
        let setup = SyncSetup(
            remote: remote, keys: d.keys ?? keys, retries: RetryPolicy(attempts: 3) { _ in })
        let there = leaves ? sentTo[place(graph, remote)] ?? [] : sent
        do {
            let joining = try await setup.checkJoin(
                graph, at: d.directory, in: Requests(self, bucket(remote)), options: options(d))
            guard case .free(let key) = joining else {
                throw Impossible(what: "\(d.name) has joined already")
            }
            d.store = try await setup.create(
                graph, key: key, at: d.directory, options: options(d))
        } catch let error as Impossible {
            throw error
        } catch {
            note("\(d.name) can't join: \(error)")
            count("joins that failed")
            return false
        }
        d.owed = there
        note("\(d.name) has begun to join \(d.entry.place), where \(list(there)) is")
        count("joins")
        if faults.contains("restore"), !isCalm, random.chance(0.7) {
            // Perhaps when it has read some of it
            if random.chance(0.2) { _ = await engineCycle(d, try open(d), .due) }
            let isPartial = try await open(d).historyProgress() != nil
            try backUp(d)
            d.isBackupPartial = isPartial
            if isPartial { count("backups made during a join") }
        }
        return true
    }

    /// Whoever says that it is complete must have what was there when it began to join.
    func checkJoined(_ d: Device) async throws {
        // What a damaged device counts as sent may not be there.
        guard damages == 0 else { return }
        guard !d.owed.isEmpty, !losesSomething, try await canWrite(d) else { return }
        let lacking = d.owed.subtracting(removed).subtracting(try await facts(d))
        if lacking.isEmpty { return }
        early.append("\(d.name) counts as complete without \(list(lacking))")
        d.owed = []
    }

    /// An unfinished join whose entry names another place can't go on, move or merge. The
    /// user corrects the entry, or joins anew at the entry's place, since nothing was
    /// written here.
    func correct(_ d: Device) async throws {
        if random.chance(0.7) {
            let place = try await open(d).syncState().place
            try await Entry(self, d).change { entry in
                entry?.graph = place.graph
                entry?.origin = nil
                if place == GraphPlace(self.oldGraph, World.oldOptions.remote) {
                    entry?.remote = World.oldOptions
                }
            }
            note("the entry of \(d.name) names \(d.entry.place) again")
            return count("entries that are corrected for an unfinished join")
        }
        let before = (d.directory, d.owed)
        close(d)
        d.directory = root.appending(path: "joined-\(UUID())")
        if try await join(d) {
            d.entry.origin = nil
            count("unfinished joins that begin anew elsewhere")
        } else {
            (d.directory, d.owed) = before
        }
    }

    /// Adds or joins, if it hasn't yet. False if the device can't sync now.
    func setUp(_ d: Device) async throws -> Bool {
        guard startsLocal else { return true }
        let setup = SyncSetup(
            remote: World.remote, keys: d.keys ?? keys, retries: RetryPolicy(attempts: 3) { _ in })
        let (graph, options, directory) = (graph, options(d), d.directory)
        do {
            if !isPresent(d) {
                let joined = try await crashable {
                    let joining = try await setup.checkJoin(
                        graph, at: directory, in: Requests(self, self.bucket), options: options)
                    switch joining {
                    case .device(let store): return store
                    case .free(let key):
                        try await self.beforeRequest("entry")
                        return try await setup.create(
                            graph, key: key, at: directory, options: options)
                    }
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
                    try await setup.add(store, to: Requests(self, self.bucket))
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
            refusals[d.name] = text
            count("setup refused: " + (text.contains("lost") ? "lost connection"
                : String(text.split(separator: "(").last?.prefix { $0 != ")" } ?? "?")))
            return false
        }
    }

    /// The old program keeps its lock here, so go on with its files.
    func crashed(_ d: Device) throws -> Bool {
        if wasStopped {
            (wasStopped, d.engine) = (false, nil)
            note("\(d.name)'s cycle was stopped")
            return false
        }
        note("\(d.name) crashes")
        count("crashes")
        let to = root.appending(path: "after-crash-\(UUID())")
        if FileManager.default.fileExists(atPath: d.directory.path) {
            // What the program still stores comes before or after this.
            let lock = isParallel ? try begin(d) : nil
            defer { sqlite3_close(lock) }
            try copyGraph(d.directory, to: to)
        }
        (d.engine, d.store, d.directory) = (nil, nil, to)
        return false
    }

    /// Begins a transaction that writes. It ends when the connection is closed.
    func begin(_ d: Device) throws -> OpaquePointer? {
        guard FileManager.default.fileExists(atPath: databasePath(d)) else { return nil }
        let db = try connection(d)
        try run("BEGIN IMMEDIATE", on: db)
        return db
    }

    func databasePath(_ d: Device) -> String {
        d.directory.appending(path: "graph.sqlite3").path
    }

    func connection(_ d: Device) throws -> OpaquePointer? {
        var db: OpaquePointer?
        guard sqlite3_open_v2(databasePath(d), &db, SQLITE_OPEN_READWRITE, nil) == SQLITE_OK
        else { throw Impossible(what: "the database of \(d.name) can't be opened") }
        sqlite3_busy_timeout(db, 60_000)
        return db
    }

    func run(_ sql: String, on db: OpaquePointer?) throws {
        guard sqlite3_exec(db, sql, nil, nil, nil) == SQLITE_OK else {
            throw Impossible(what: "\(sql): \(String(cString: sqlite3_errmsg(db)))")
        }
    }

    /// From now on, the database refuses some segments, or none if the condition is nil.
    func refuseSegments(_ d: Device, _ condition: String?) throws {
        guard FileManager.default.fileExists(atPath: databasePath(d)) else { return }
        let db = try connection(d)
        defer { sqlite3_close(db) }
        try run("DROP TRIGGER IF EXISTS refuse", on: db)
        guard let condition else { return }
        try run(
            "CREATE TRIGGER refuse BEFORE INSERT ON segment WHEN \(condition) "
                + "BEGIN SELECT RAISE(ABORT, 'refused'); END", on: db)
    }

    /// iCloud Keychain brings all keys to all devices.
    func syncKeys() async throws {
        let stores = devices.compactMap(\.keys)
        for from in stores {
            let items = await from.items(of: graph).sorted { $0.key.hex < $1.key.hex }
            for (id, key) in items {
                for to in stores where await to.items(of: graph)[id] == nil {
                    await to.add(try GraphKeys(graph: graph, storedKey: key, id: id))
                }
            }
        }
    }

    // MARK: Retiring, rejoining and pausing

    /// The ids whose retirement a command has reported. That is final in the
    /// bucket and graph where it was made, so only the last one counts.
    var retired: Set<DeviceID> {
        get { retiredIDs }
        set { retiredIDs = newValue }
    }

    func pause(_ d: Device) async throws {
        guard isPresent(d), !d.entry.isStopped else { return }
        try await GraphRecovery(try open(d), entry: Entry(self, d)).pause()
        note("\(d.name) is paused")
        count("pauses")
    }

    /// Whether somebody can still bring what only the bucket has that this device
    /// syncs with. Nobody does once everyone else has left it, or has only the step to take.
    func isCarriedOver(_ d: Device) async throws -> Bool {
        guard try await isAtOld(d) else { return true }
        for other in devices where other !== d {
            if try await isAtOld(other), try await isSetToOld(other) { return true }
        }
        count("retired devices that were the last in the old bucket")
        return false
    }

    /// Asks for something and waits, as a command does.
    func ask(_ d: Device, _ kind: DeviceRequest.Kind) async throws {
        let wasBusy = d.isBusy
        depth += 1
        d.isBusy = true
        defer {
            depth -= 1
            d.isBusy = wasBusy
        }
        guard try await resumed(d) else { return }
        let own = try await open(d).deviceID()
        note("\(d.name) (\(own.hex.prefix(4))) is asked to \(kind)")
        do {
            guard let outcome = try await crashable({ try await self.asking(d, kind) }) else {
                _ = try crashed(d)
                return
            }
            guard let outcome else { return count("interrupted commands") }
            note("\(d.name): \(outcome)")
            switch (kind, outcome) {
            case (.retire(let other), _):
                if try await !isAtOld(d) { retired.insert(other) }
                count("others retired")
            case (
                .retireThis(let isForced),
                .retiredThis(let left)
            ):
                if try await !isAtOld(d) { retired.insert(own) }
                count(isForced ? "devices retired by force" : "devices retired")
                let known = heldAndMissing(d)
                let (missing, isRepairing) = (left.missing, left.isRepairing)
                if known > 0 { count("devices retired while the bucket lacks what they hold") }
                if missing != known {
                    leftBehind.append("\(d.name) names \(missing) missing changes of \(known)")
                }
                // A user who is told that something is only here doesn't erase it, nor one who
                // is told that nothing was compared with the bucket.
                if left.unsent == 0, missing == 0, left.files == 0, !isRepairing, !left.hasLost,
                    left.marksError == nil,
                    left.check == .listed || left.check == .joining, !isCalm, devices.count > 1,
                    d.hidden?.away == nil,
                    devices.contains(where: { $0 === d }), random.chance(0.5),
                    try await isCarriedOver(d) {
                    if !d.damage.isEmpty { erased.append((d, held(d))) }
                    close(d)
                    devices.removeAll { $0 === d }
                    stops[d.name] = nil
                    note("\(d.name) is erased")
                    count("retired devices that are erased")
                }
            case (_, .rejoined(let id)):
                if try await open(d).deviceID() != id { early.append("\(d.name) isn't \(id.hex)") }
                count("rejoins")
            default: early.append("\(d.name): \(outcome) for \(kind)")
            }
        } catch let error as Impossible {
            throw error
        } catch {
            note("\(d.name) isn't served: \(error)")
            let code = "\(error)".split(separator: "(").last?.prefix { $0 != ")" }
            count("refused requests: \(code ?? "?")")
            if code == "move-pending", d.entry.origin == nil {
                early.append("\(d.name) is refused with move-pending without a request")
            }
        }
    }

    /// Nil if the command is killed.
    func asking(_ d: Device, _ kind: DeviceRequest.Kind) async throws -> DeviceRequest.Outcome? {
        let store = try open(d)
        let own = try await store.deviceID()
        let target = if case .retire(let other) = kind { other } else { own }
        let ask = Ask(from: d.name, by: own, of: target, isRejoin: kind == .rejoin)
        asks[ask, default: []].append(clock + d.offset)
        let request = try await DeviceRequest.begin(kind, store, entry: Entry(self, d))
        do {
            return try await waiting(d, request, store, ask, kind)
        } catch let error as Impossible {
            throw error
        } catch let error as DeviceRequestError {
            // It says that nothing was done and that nothing will be.
            if !"\(error)".contains("(retirement-unconfirmed)") { asks[ask] = [] }
            throw error
        }
    }

    /// When commands said that they wait for something
    struct Ask: Hashable {
        // Copies have the same id, and a refusal ends the wait of only one.
        var from = ""
        var by: DeviceID, of: DeviceID, isRejoin: Bool
    }

    /// A rejoin can give the device a new id while an interrupted request is still valid,
    /// so a request counts under each id that its device has had. A clock that was set back
    /// makes it look younger than it is, which the engine allows by a minute too.
    func isWaitedFor(_ ask: Ask, at time: Int64) -> Bool {
        let least: Int64 = faults.contains("clocks") ? -60_000 : 0
        let names = ids.filter { $0.value.contains(ask.by) }.keys
        let same = names.reduce(into: Set([ask.by])) { $0.formUnion(ids[$1]!) }
        return asks.contains { made, times in
            made.of == ask.of && made.isRejoin == ask.isRejoin && same.contains(made.by)
                && times.contains { (least...60_000).contains(time - $0) }
        }
    }

    func waiting(
        _ d: Device, _ request: DeviceRequest, _ store: LogStore, _ ask: Ask,
        _ kind: DeviceRequest.Kind
    ) async throws -> DeviceRequest.Outcome? {
        for _ in 0..<12 {
            asks[ask, default: []].append(clock + d.offset)
            ids[d.name, default: [ask.by]].insert(try await store.deviceID())
            if case .ended(let outcome) = try await request.advance() { return outcome }
            if !isCalm {
                if random.chance(0.05), depth < 3 {
                    count("second commands")
                    try await self.ask(d, kind)
                    guard devices.contains(where: { $0 === d }) else { return nil }
                }
                if random.chance(0.05) {
                    count("sleeps during a command")
                    clock += 3_600_000
                }
                if random.chance(0.1) { try await edit(d) }
                if faults.contains("pause"), random.chance(0.05) { try await pause(d) }
                if random.chance(0.05) { return nil }
            }
            if !d.entry.isStopped {
                _ = try await engine(of: d, store).completeCycle()
            }
            clock += 40_000
        }
        asks[ask, default: []].append(clock + d.offset)
        return try await request.giveUp("It took too long (test)")
    }

    func retireOrRejoin(_ d: Device) async throws {
        guard isPresent(d) else { return }
        let store = try open(d)
        let state = try await store.syncState()
        if state.isRetired { return try await ask(d, .rejoin) }
        let others = try await store.devices()
            .filter { $0.device != state.device && $0.retired == nil }
            .map(\.device).sorted { $0.hex < $1.hex }
        switch Double.random(in: 0..<1, using: &random) {
        case ..<0.35:
            if let other = others.randomElement(using: &random) { try await ask(d, .retire(other)) }
        case ..<0.75: try await ask(d, .retireThis(isForced: random.chance(0.3)))
        default: try await ask(d, .rejoin)
        }
    }

    /// Until nobody is retired or paused
    func reviveAll() async throws {
        for _ in 0..<6 {
            var isDone = true
            for d in devices {
                try await pass(d, .now)
                if try await open(d).syncState().isRetired {
                    isDone = false
                    try await ask(d, .rejoin)
                }
            }
            if isDone { return }
        }
        throw Impossible(what: "somebody stays retired")
    }

    // MARK: Merging and moving

    var leaves: Bool { !faults.isDisjoint(with: ["merge", "move"]) }
    var merges: Bool { faults.contains("merge") }

    func bucket(_ remote: SyncRemote) -> InMemoryObjectStore {
        remote == World.remote ? bucket : oldBucket
    }

    /// As the database says
    func isAtOld(_ d: Device) async throws -> Bool {
        // Opening one that hasn't joined yet would create it without a join.
        guard leaves, isPresent(d) else { return false }
        let state = try await open(d).syncState()
        if merges { return state.graph == oldGraph }
        return state.remote == World.oldOptions.remote
    }

    /// Whether its configuration names the old place too
    func isSetToOld(_ d: Device) async throws -> Bool {
        d.entry.place == GraphPlace(oldGraph, World.oldOptions.remote)
    }

    func place(_ graph: GraphID, _ remote: SyncRemote) -> String { graph.hex + remote.bucket }
    var oldPlace: String { place(oldGraph, World.oldOptions.remote) }

    /// What is only in the old bucket, or nowhere, when nobody can get it any more
    func countLost() async throws {
        // There the end looks into the logs instead.
        if faults.contains("damage") { return }
        var held: Set<Int> = sentTo[place(graph, World.remote)] ?? []
        for d in devices {
            held.formUnion(try await facts(d))
            // A rebuild brings back what the device has shown.
            if d.backupOwed != nil, try await !canWrite(d) { held.formUnion(d.owed) }
            if try await isAtOld(d), try await isSetToOld(d) {
                held.formUnion(sentTo[oldPlace] ?? [])
            }
        }
        mayBeLost.formUnion(added.subtracting(held))
    }

    /// Resumes a graph that is paused, or that a stopped program has left with its mark. False
    /// if it still doesn't sync.
    func resumed(_ d: Device) async throws -> Bool {
        guard d.entry.isStopped else { return true }
        if !isCalm, random.chance(0.4) { return false }
        let recovery = GraphRecovery(try open(d), entry: Entry(self, d))
        let done: Bool? = try await crashable {
            try await recovery.resume()
            return true
        }
        guard done != nil else { return try crashed(d) }
        note("\(d.name) is resumed")
        count("graphs resumed after a stop")
        return true
    }

    /// Merges or moves the device's graph. The next engine takes the step.
    func leave(_ d: Device) async throws {
        // The engine has stopped if it couldn't remove a request that isn't for this database.
        if try await isAtOld(d), d.entry.origin == nil || d.engine != nil,
            try await !canWrite(d) {
            if try await !isSetToOld(d), try await open(d).historyProgress() != nil {
                return try await correct(d)
            }
            // It is refused until everything is read, or until the rebuild has ended.
            try await pass(d, .now)
        }
        try await askToLeave(d)
        if joins || faults.contains("rebuild"), d.entry.origin != nil, d.backup != nil, !isCalm,
            random.chance(d.isBackupPartial ? 0.8 : 0.3) {
            try goBack(d)
            try await countLost()
            let isPartial = try await !canWrite(d)
            count((isPartial ? "unfinished joins or rebuilds" : "databases")
                + " that went back while a move waits")
        }
        if d.entry.origin != nil, isCalm || random.chance(0.6) { try await pass(d) }
    }

    func askToLeave(_ d: Device) async throws {
        depth += 1
        d.isBusy = true
        defer {
            depth -= 1
            d.isBusy = false
        }
        guard try await resumed(d), try await isAtOld(d), d.entry.origin == nil else { return }
        // Merging would do without that.
        if !merges, try await open(d).syncState().isRetired {
            note("\(d.name) is retired, so it can't move")
            return
        }
        // An older database under a newer entry
        if try await !isSetToOld(d) { count("graphs behind their entry that leave again") }
        note("\(d.name) begins to \(merges ? "merge" : "move")")
        do {
            let done = try await crashable { try await self.leaving(d) }
            if done == nil { _ = try crashed(d) }
        } catch let error as Impossible {
            throw error
        } catch {
            note("\(d.name) can't leave: \(error)")
            let text = "\(error)"
            count("refused to leave: " + (text.contains("lost") ? "lost connection"
                : String(text.split(separator: "(").last?.prefix { $0 != ")" } ?? "?")))
            if isCalm { stops[d.name] = text }
        }
        // It holds after a crash too: the request may have been written.
        try await countLost()
    }

    func leaving(_ d: Device) async throws -> Bool {
        let store = try open(d)
        var recovery = GraphRecovery(store, entry: Entry(self, d))
        recovery.patience = .milliseconds(50)
        let plan = merges
            ? try await recovery.planMerge(
                into: graph, at: World.newOptions, in: Requests(self, bucket), keys: keys,
                retries: RetryPolicy(attempts: 3) { _ in })
            : try await recovery.planMove(
                to: World.newOptions, in: Requests(self, bucket))
        var report: LeavingReport?
        let there = sentTo[oldPlace] ?? []
        if plan.needsLook {
            let looked = try await look(d, store)
            report = looked
            if !looked.isComplete { count("looks that weren't complete") }
            note("\(d.name) looked: \(looked.isComplete ? "complete" : "\(looked)")")
            // Things go on while the user decides.
            if !isCalm, random.chance(0.4) { try await edit(d) }
            if !isCalm, random.chance(0.5), try await isSetToOld(d) {
                try await others(d)
                count("cycles after a look")
                _ = await engineCycle(d, store)
            }
        } else {
            count("graphs that need no look")
        }
        if !isCalm, faults.contains("crash"), random.chance(0.4) {
            crashIn = .random(in: 0..<7, using: &random)
        }
        try await recovery.carryOut(plan, after: report)
        if report?.isComplete == true { try await checkLook(d, there) }
        count(merges ? "merges" : "moves")
        note("\(d.name) is to leave")
        return true
    }

    /// The step to a new place, which is part of starting an engine
    func goToItsPlace(_ d: Device, _ store: LogStore) async throws {
        guard let origin = d.entry.origin else { return }
        let before = try await store.syncState()
        let (_, failure) = try await Entry(self, d).finishRequest(of: store, as: d.entry)
        let after = try await store.syncState()
        if let failure {
            note("\(d.name) keeps its request: \(failure)")
            count("requests that couldn't be removed")
        }
        if before.maintenance == .joining {
            // It would count as complete at the new place.
            if after.place != before.place { early.append("the incomplete \(d.name) has left") }
            return count("unfinished joins that don't take the step")
        }
        if before.place == origin.from, before.device != origin.device {
            // A backup from before the device rejoined. The user moves it again.
            if after.place != before.place {
                early.append("another device than \(d.name) has left")
            }
            return count("older devices that don't take the step")
        }
        if after.place != d.entry.place { early.append("\(d.name) is at \(after.place)") }
        if after.place == before.place {
            if after.device != before.device { early.append("\(d.name) took its step twice") }
            return count("requests with nothing left to do")
        }
        note("\(d.name) has left")
        count("steps to a new place")
        try await askFor(d, store)
    }

    /// After each cycle, the engine tries again to remove a request that stayed.
    func removeRequest(_ d: Device, _ engine: SyncEngine) async throws {
        guard d.entry.origin != nil, d.engine === engine else { return }
        do {
            _ = try await Entry(self, d, isOwn: true).removeRequest(of: open(d), as: d.entry)
            count("requests removed while the engine runs")
        } catch is EntryHasChanged {
            // Whoever changed it has ended this engine.
            if d.engine === engine { early.append("\(d.name) can't remove its request") }
        } catch let error as POSIXError {
            note("\(d.name) still keeps its request: \(error)")
            count("requests that couldn't be removed again")
        }
    }

    /// Nil if the program crashed, or if the step to a new place failed.
    func start(_ d: Device, _ store: LogStore) async throws -> SyncEngine? {
        guard d.engine == nil, d.entry.origin != nil else { return try await engine(of: d, store) }
        if !isCalm, depth == 1, faults.contains("crash"), random.chance(0.3) {
            crashIn = .random(in: 0..<4, using: &random)
        }
        do {
            if let engine = try await crashable({ try await self.engine(of: d, store) }) {
                return engine
            }
            count("crashes during the step to a new place")
            _ = try crashed(d)
        } catch let error as POSIXError {
            note("\(d.name) can't take the step: \(error)")
            count("steps that failed")
        }
        return nil
    }

    func engineCycle(
        _ d: Device, _ store: LogStore, _ occasion: SyncEngine.Occasion = .now
    ) async -> SyncEngine.Cycle? {
        try? await engine(of: d, store).cycle(occasion)
    }

    /// After a complete look, the device has all that the old bucket had when the
    /// look began, and every file of what it shows.
    func checkLook(_ d: Device, _ there: Set<Int>) async throws {
        guard damages == 0 else { return }
        let shown = try await facts(d)
        let lacking = there.subtracting(removed).subtracting(shown)
        if !lacking.isEmpty { early.append("\(d.name) left without \(list(lacking))") }
        let store = try open(d)
        let unread = try named(d)
        if unread > 0 { early.append("\(d.name) left without \(unread) changes it knew of") }
        for (hash, fact) in versions where shown.contains(fact) {
            if try await isBlob(hash, store, fact), !store.blobs.contains(hash) {
                early.append("\(d.name) left without the file of \(fact)")
            }
        }
    }

    /// Rows of a query in the device's database, for traces
    func rows(_ d: Device, _ sql: String) -> String {
        var db: OpaquePointer?, query: OpaquePointer?
        defer {
            sqlite3_finalize(query)
            sqlite3_close(db)
        }
        let path = d.directory.appending(path: "graph.sqlite3").path
        guard sqlite3_open_v2(path, &db, SQLITE_OPEN_READWRITE, nil) == SQLITE_OK,
            sqlite3_prepare_v2(db, sql, -1, &query, nil) == SQLITE_OK
        else { return String(cString: sqlite3_errmsg(db)) }
        var rows: [String] = []
        while sqlite3_step(query) == SQLITE_ROW {
            rows.append((0..<sqlite3_column_count(query)).map {
                sqlite3_column_text(query, $0).map { String(cString: $0) } ?? "-"
            }.joined(separator: " "))
        }
        return "[" + rows.joined(separator: "; ") + "]"
    }

    func newestChange(_ d: Device) -> String {
        rows(
            d,
            """
            SELECT lower(substr(hex(id),1,8)) FROM change
            WHERE n = (SELECT max(n) FROM change)
            """)
    }

    func tags(_ d: Device, _ node: NodeID) -> String {
        let id = "\(node)"
        let named = "lower(substr(hex(c.id),1,8)) || '.' || t.idx"
        let change = "t JOIN change c ON c.n = t.change WHERE t.n = '\(id)'"
        return "\(d.name) node tags " + rows(d, "SELECT \(named) FROM node \(change)")
            + " data " + rows(d, "SELECT \(named), t.hash IS NULL FROM data \(change)")
            + " only named "
            + rows(d, "SELECT lower(substr(hex(id),1,8)) FROM change WHERE state = 0")
    }

    /// How many changes the device only knows by name
    func named(_ d: Device) throws -> Int {
        var db: OpaquePointer?, query: OpaquePointer?
        defer {
            sqlite3_finalize(query)
            sqlite3_close(db)
        }
        let path = d.directory.appending(path: "graph.sqlite3").path
        guard sqlite3_open_v2(path, &db, SQLITE_OPEN_READWRITE, nil) == SQLITE_OK,
            sqlite3_prepare_v2(
                db, "SELECT count(*) FROM change WHERE state = 0", -1, &query, nil) == SQLITE_OK,
            sqlite3_step(query) == SQLITE_ROW
        else { throw Impossible(what: "the database of \(d.name) can't be read") }
        return Int(sqlite3_column_int64(query, 0))
    }

    func isBlob(_ hash: ContentHash, _ store: LogStore, _ fact: Int) async throws -> Bool {
        guard let node = nodes.first(where: { $0.value == nodeOf[fact] })?.key else { return false }
        return try await store.dataVersions(of: node).contains {
            if case .content(hash, _, nil) = $0.content { true } else { false }
        }
    }

    /// Another device writes to the bucket that this one is about to leave. If its
    /// files can't be sent, it sends later changes, which name those that wait.
    func others(_ d: Device) async throws {
        guard !isCalm, faults.contains("between"), random.chance(0.5) else { return }
        let others = devices.filter { !$0.isBusy && $0.entry == d.entry }
        guard let other = others.randomElement(using: &random), try await isAtOld(other) else {
            return
        }
        failsFiles = random.chance(0.6)
        defer { failsFiles = false }
        try await tolerate(other) {
            for _ in 0..<3 { try await self.edit(other) }
            try await self.pass(other, .now)
        }
        count("other devices that write during a look")
    }
    var failsFiles = false

    func look(_ d: Device, _ store: LogStore) async throws -> LeavingReport {
        let look = try await LastLook.begin(store, configured: d.entry.place)
        var problem: String?
        for _ in 0..<30 {
            try await others(d)
            switch try await look.advance() {
            case .ended(let report): return report
            case .waiting(let now): problem = now
            }
            if !d.entry.isStopped {
                let engine = try await engine(of: d, store)
                _ = try await engine.completeCycle()
                _ = try await engine.serveWants()
            }
            clock += 40_000
        }
        return try await look.giveUp(problem ?? "It took too long (test)")
    }

    // MARK: Requests

    func failsNow(_ chance: Double = 0.04) -> Bool {
        guard !isCalm, isOut || faults.contains("requests"),
            random.chance(isOut ? 0.5 : chance)
        else { return false }
        count("failed requests")
        return true
    }

    func beforeRequest(_ key: String, of requests: Requests? = nil) async throws {
        for d in devices where d.isBusy && d.asked != nil { try await checkRepair(d) }
        if faults.contains("damage"), !isCalm, depth == 1, random.chance(0.004),
            let d = devices.first(where: { $0.isBusy }) {
            if !faults.contains("lost") { try damage(d) }
        }
        if let left = crashIn, depth == 1 {
            crashIn = left - 1
            if left == 0 {
                // The program ends here: what waits for this request never goes on.
                requests?.isDead = true
                crash()
                await withUnsafeContinuation { (_: UnsafeContinuation<Void, Never>) in }
            }
        }
        if let left = stopIn, let stop, depth == 1 {
            stopIn = left - 1
            if left == 0 {
                stop()
                throw CancellationError()
            }
        }
        if !isCalm, depth == 1, faults.contains("repair"), random.chance(0.02),
            let d = devices.first(where: { $0.isBusy }), let store = d.store,
            try await store.syncState().repair != nil {
            try await ask(d)
            count("second requests during a repair")
        }
        if !isCalm, depth == 1, faults.contains("merged"), random.chance(0.03) { try await merge() }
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
        try await tolerate(other) {
            if self.random.chance(0.4) {
                try await self.edit(other)
            } else {
                try await self.pass(other)
            }
        }
    }

    // MARK: Steps

    func facts(_ d: Device) async throws -> Set<Int> {
        let store = try open(d)
        var facts = Set(try await store.nodes().compactMap { nodes[$0] })
        if !edges.isEmpty { facts.formUnion(try await store.edges().compactMap { edges[$0] }) }
        for node in nodes.keys.sorted(by: { nodes[$0]! < nodes[$1]! }) {
            for version in try await store.dataVersions(of: node) {
                if let hash = version.content.hash, let fact = fact(of: hash, d) {
                    facts.insert(fact)
                }
            }
        }
        return facts
    }

    func edit(_ d: Device) async throws {
        let last = isPresent(d) ? newestChange(d) : ""
        if faults.contains("damage") { try await record(d) } else { try await makeEdit(d) }
        if faults.contains("lost"), isPresent(d), newestChange(d) != last { checkNumber(d) }
        if faults.contains("clocks"), isPresent(d), newestChange(d) != last { checkTime(d) }
        if faults.contains("drift"), isPresent(d), newestChange(d) != last { checkOrder(d) }
    }

    func makeEdit(_ d: Device) async throws {
        clock += .random(in: 0...50, using: &random)
        guard try await canWrite(d) else {
            guard isPresent(d), random.chance(0.3) else { return }
            if (try? await open(d).write { try $0.createNode() }) != nil {
                early.append("the incomplete \(d.name) took an edit")
            }
            return count("edits that an incomplete device refuses")
        }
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
            if !edges.isEmpty {
                for edge in try await store.edges() {
                    guard let fact = edges[edge] else { continue }
                    if [edge.source, edge.label, edge.sink].contains(node) { gone.insert(fact) }
                }
            }
            if rows(d, "SELECT 1 FROM node WHERE n = '\(node)'") != "[]" {
                sawAdd.insert(nodes[node]!)
            }
            if faults.contains("trace") {
                note("before the removal of \(nodes[node]!): " + tags(d, node))
            }
            _ = try await store.write { try $0.deleteNode(node) }
            if faults.contains("trace") {
                note("after: " + tags(d, node) + " its change "
                    + newestChange(d))
            }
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
            origins[fact] = [d.name]
            d.unsent.insert(fact)
            note("\(d.name) writes data \(fact) over \(list(gone))")
            if faults.contains("hidden"), size > 0, d.hidden == nil, !isCalm, random.chance(0.5) {
                try hide(content.hash!, d, store)
            }
            count(size == 0 ? "data" : "blobs")
        case ..<0.75 where faults.contains("edges") && shown.count > 1:
            let ends = (0..<3).map { _ in shown.randomElement(using: &random)! }
            let edge = LogEdge(source: ends[0], label: ends[1], sink: ends[2])
            guard edges[edge] == nil else { return }
            _ = try await store.write { try $0.insertEdge(edge) }
            edges[edge] = fact
            added.insert(fact)
            authors[fact] = d.name
            origins[fact] = [d.name]
            d.unsent.insert(fact)
            note("\(d.name) adds edge \(fact)")
            count("edges")
        default:
            // A change that needs several parts, and that a rebuild applies by itself
            let isLarge = makesLarge
            nodes[try await store.write { change in
                let node = try change.createNode()
                let other = isLarge ? try change.createNode() : node
                for i in 0..<(isLarge ? 4_100 : 0) {
                    let text = Data("\(node) \(i)".utf8) + Data(count: 1_000)
                    try change.setData(
                        .content(hash: ContentHash(of: text), size: UInt64(text.count), inline: text),
                        of: other)
                }
                return node
            }] = fact
            if faults.contains("trace") {
                note("change " + newestChange(d))
            }
            added.insert(fact)
            authors[fact] = d.name
            origins[fact] = [d.name]
            d.unsent.insert(fact)
            note("\(d.name) adds node \(fact)")
        }
    }

    func remove(_ facts: Set<Int>, _ d: Device) {
        removed.formUnion(facts)
        lastRemoved = facts
        d.unsentRemovals.formUnion(facts)
        for fact in facts { removers[fact, default: []].insert(d.name) }
    }

    func versionsShown(_ store: LogStore, _ node: NodeID) async throws -> Set<Int> {
        Set(try await store.dataVersions(of: node).compactMap {
            $0.content.hash.flatMap { versions[$0] }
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
        let sending = d.unsent, sendingRemovals = d.unsentRemovals
        let occasion = given
            ?? [.now, .now, .now, .due, .due, .flush].randomElement(using: &random)!
        note("\(d.name) syncs (\(occasion))")
        let sentBefore = sent
        guard try await setUp(d), try await resumed(d) else { return }
        try await checkJoined(d)
        let store = try open(d)
        if faults.contains("kills"), try await store.syncState().maintenance == nil,
            try await !store.keepsAllFiles() {
            try await store.keepAllFiles(true)
        }
        guard let engine = try await start(d, store) else { return }
        let id = try await store.deviceID(), start = clock + d.offset
        // A request made before can still be carried out under a newer id.
        ids[d.name, default: []].insert(id)
        let refuses = !isCalm && faults.contains("unstored") && random.chance(0.3)
        if refuses {
            count("cycles with a full disk")
            try refuseSegments(d, [
                "1", "NEW.last % 2 = 0", "NEW.last % 3 = 1",
                "(SELECT count(*) FROM segment) >= \(Int.random(in: 0..<30, using: &random))",
            ].randomElement(using: &random)!)
        }
        let wasJoining = try await store.syncState().maintenance == .joining
        let ended = try await cycle(d, engine, occasion)
        if refuses { try refuseSegments(d, nil) }
        if let now = try? await open(d).deviceID(), now != id,
            !isWaitedFor(Ask(by: id, of: id, isRejoin: true), at: start) {
            early.append("nobody waited for the rejoin of \(id.hex.prefix(4))")
        }
        guard let cycle = ended else {
            _ = try crashed(d)
            if refuses { try refuseSegments(d, nil) }
            // It can have ended its join before.
            if startsLocal, try await open(d).historyProgress() == nil { d.hasJoined = true }
            return
        }
        try await checkJoined(d)
        if wasJoining, cycle.sent > 0 { early.append("the incomplete \(d.name) sent changes") }
        if isCalm, cycle.hasDiscovered, d.engine === engine, d.entry.origin != nil {
            early.append("\(d.name) keeps its request after a discovery")
        }
        if let add = d.add, try await takesPart(d) { claims.insert(add) }
        if startsLocal, try await takesPart(d) { everShown.formUnion(try await facts(d)) }
        if startsLocal, d.add == nil, !d.hasJoined, try await store.historyProgress() == nil {
            d.hasJoined = true
            let lacking = sentBefore.subtracting(removed).subtracting(try await facts(d))
            // A damaged device can only seem to have sent them.
            if !lacking.isEmpty, damages == 0 {
                early.append("\(d.name) had joined without \(list(lacking))")
            }
        }
        let left = try await store.unsentChanges().count
        if left == 0, try await takesPart(d) {
            d.unsent.subtract(sending)
            d.unsentRemovals.subtract(sendingRemovals)
            sent.formUnion(sending)
            let state = try await store.syncState()
            if leaves, let remote = state.remote {
                sentTo[place(state.graph, remote), default: []].formUnion(try await facts(d))
            }
        }
        let notices = try await store.notices().filter { !$0.contains("a copy of this") }
        stops[d.name] = notices.isEmpty ? nil : notices.joined(separator: "; ")
        if cycle.state != .syncing { stops[d.name, default: ""] += " is \(cycle.state)" }
        if let error = cycle.error {
            let text = error.replacing(#/[0-9a-f]{16,}/#, with: "…").prefix(90)
            count(error.contains("lost") ? "cycles that failed" : "other error: \(text)")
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
        let state = try await store.syncState()
        guard d.askedAt == place(state.graph, d.entry.remote.remote) else { return d.asked = nil }
        let lacking = asked.subtracting(await bucket(d.entry.remote.remote).keys)
        if !lacking.isEmpty {
            early.append("the repair of \(d.name) ended without \(lacking.count) files")
            let gone = versions.filter { hash, _ in
                lacking.contains(blobName(hash)) || lacking.contains(blobName(hash, in: oldGraph))
            }.map(\.value)
            let repaired = try await store.repairReport().map { "\($0)" } ?? "?"
            let held = gone.map { f in store.blobs.contains(versions.first { $0.value == f }!.key) }
            note("LACKS \(lacking.map { $0.suffix(12) }) the files of \(gone.sorted()) in "
                + "\(d.entry.remote.bucket), held: \(held), \(repaired)")
        }
        d.asked = nil
        count("repairs that ended")
    }

    /// Nil if the engine crashed.
    func cycle(
        _ d: Device, _ engine: SyncEngine, _ occasion: SyncEngine.Occasion
    ) async throws -> SyncEngine.Cycle? {
        guard depth == 1 else {
            let cycle = try await engine.completeCycle(occasion)
            try await removeRequest(d, engine)
            return cycle
        }
        return try await crashable(isStoppable: true) {
            let cycle = try await self.steps(d, engine, occasion)
            try await self.removeRequest(d, engine)
            return cycle
        }
    }

    /// Nil if the program crashed.
    func crashable<T: Sendable>(
        isStoppable: Bool = false, _ body: @escaping () async throws -> T
    ) async throws -> T? {
        guard depth == 1 else { return try await body() }
        defer { (crash, beside, stop) = ({}, nil, nil) }
        return try await withCheckedThrowingContinuation { continuation in
            crash = { continuation.resume(returning: nil) }
            let task = Task {
                var result: Result<T?, any Error>
                do { result = .success(try await body()) } catch { result = .failure(error) }
                if wasStopped { result = .success(nil) }
                continuation.resume(with: result)
            }
            guard isStoppable else { return }
            stop = { [unowned self] in
                (wasStopped, stop) = (true, nil)
                count("cycles that were stopped")
                task.cancel()
            }
        }
    }

    /// Everything that can be done, or some of it in another order
    func steps(
        _ d: Device, _ engine: SyncEngine, _ occasion: SyncEngine.Occasion
    ) async throws -> SyncEngine.Cycle {
        // What a client or the pins want, as the engine's other task does
        if faults.contains("kills") { _ = try await engine.serveWants() }
        if isCalm || !faults.contains("between") || random.chance(0.5) {
            return try await engine.completeCycle(occasion)
        }
        beside = engine
        let cycle = await engine.cycle(occasion)
        beside = nil
        if random.chance(0.3) { return cycle }
        try await removeRequest(d, engine)
        _ = try await engine.serveFiles()
        beside = engine
        return await engine.cycle(occasion)
    }

    func engine(of d: Device, _ store: LogStore) async throws -> SyncEngine {
        if let engine = d.engine { return engine }
        var free = try await EngineLock.tryAcquire(graph: d.directory)
        // An engine whose cycle was stopped can take a moment to end.
        for _ in 0..<1_000 where free == nil && faults.contains("stopped") {
            try await Task.sleep(for: .milliseconds(5))
            free = try await EngineLock.tryAcquire(graph: d.directory)
        }
        guard let lock = free else {
            throw Impossible(what: "the engine's lock of \(d.name) is held")
        }
        try await goToItsPlace(d, store)
        let cache = d.directory.appending(path: "cache")
        try FileManager.default.createDirectory(at: cache, withIntermediateDirectories: true)
        var options = EngineOptions(cache: cache, deviceName: { "device" }, program: "test")
        options.retries = RetryPolicy(attempts: 3) { _ in }
        options.fetchesInFlight = isParallel ? .random(in: 1...8, using: &random) : 1
        options.filesInFlight = 1
        options.now = { [unowned self] in start + .milliseconds(clock - World.firstTime) }
        let remote = d.entry.remote.remote
        let requests = Requests(self, bucket(remote))
        options.sleep = { [unowned self] in
            if isParallel {
                // Others can be answered meanwhile. Nothing happens in a program that was killed.
                if World.hasThreads {
                    try await Task.sleep(for: .microseconds(.random(in: 0...3_000)))
                } else {
                    for _ in 0..<Int.random(in: 0...30) { await Task.yield() }
                }
                if requests.isDead { try await Task.sleep(for: .seconds(1_000_000)) }
                // The clock stands still, since something else may use it now.
                return
            }
            clock += Int64($0 / .milliseconds(1))
        }
        options.isStopped = { d.entry.isStopped }
        let engine = SyncEngine(
            store: store, lock: lock, bucket: requests, graph: d.entry.graph, remote: remote,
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
        try copyGraph(d.directory, to: to.directory)
        (to.unsent, to.keys, to.add, to.hasJoined) = (d.unsent, d.keys, d.add, d.hasJoined)
        to.unsentRemovals = d.unsentRemovals
        (to.asked, to.askedAt, to.entry) = (d.asked, d.askedAt, d.entry)
        to.owed = d.owed
        (to.damage, to.owes, to.olderFile) = (d.damage, d.owes, d.olderFile)
        to.offset = d.offset
        for (fact, author) in authors where author == d.name { authors[fact] = nil }
        for (fact, names) in origins where names.contains(d.name) {
            origins[fact]!.insert(to.name)
        }
        for (fact, names) in removers where names.contains(d.name) {
            removers[fact]!.insert(to.name)
        }
        devices.append(to)
        note("\(to.name) is a copy of \(d.name)")
        count("copies")
    }

    func disk(_ d: Device) async throws {
        guard isPresent(d) else { return }
        close(d)
        if d.backup != nil, random.chance(0.5) { return try goBack(d) }
        if faults.contains("rebuild"), random.chance(0.5), try await canWrite(d) {
            let shown = try await facts(d)
            try backUp(d)
            try beginRebuild(d.backup!)
            (d.isBackupPartial, d.backupOwed) = (true, shown)
            count("backups made during a rebuild")
        } else {
            try backUp(d)
        }
    }

    /// Leaves a database as a rebuild does that is interrupted after its first transaction.
    func beginRebuild(_ directory: URL) throws {
        var db: OpaquePointer?
        defer { sqlite3_close(db) }
        let path = directory.appending(path: "graph.sqlite3").path
        guard sqlite3_open_v2(path, &db, SQLITE_OPEN_READWRITE, nil) == SQLITE_OK else {
            throw Impossible(what: "a backup can't be opened")
        }
        try run(
            """
            BEGIN IMMEDIATE;
            INSERT INTO meta (key, value) VALUES ('maintenance', 'rebuilding');
            DELETE FROM edge; DELETE FROM node; DELETE FROM node_time;
            DELETE FROM tombstone; DELETE FROM data;
            UPDATE change SET state = 1 WHERE state = 3;
            COMMIT
            """, on: db)
    }

    func goBack(_ d: Device) throws {
        guard let backup = d.backup else { return }
        close(d)
        d.asked = nil
        d.directory = root.appending(path: "restored-\(UUID())")
        try copyGraph(backup, to: d.directory)
        mayBeLost.formUnion(d.unsent)
        d.unsent = []
        if let owed = d.backupOwed { d.owed = owed }
        if !d.damage.isEmpty { d.owes = held(d) }
        note("\(d.name) goes back")
        count("databases that went back")
    }

    func backUp(_ d: Device) throws {
        close(d)
        let to = root.appending(path: "backup-\(UUID())")
        try copyGraph(d.directory, to: to)
        (d.backup, d.isBackupPartial, d.backupOwed) = (to, false, nil)
        note("backup of \(d.name)")
    }

    func loseObject(_ key: String) async throws {
        try await faulty.delete(key)
        for d in devices { d.asked?.remove(key) }
    }

    /// The bucket that loses something now
    var faulty: InMemoryObjectStore { losesOld ? oldBucket : bucket }
    var losesOld = false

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

    /// Segments whose changes another one holds too, and that one
    var merged: [(old: [String], new: String)] = []

    /// What a later program may do with the segments of a log
    func merge() async throws {
        if random.chance(0.4), let k = merged.indices.randomElement(using: &random) {
            let (old, new) = merged.remove(at: k)
            let present = Set(await bucket.keys)
            guard present.contains(new) else { return }
            var left: [String] = []
            for key in old where present.contains(key) {
                if random.chance(0.8) { try await bucket.delete(key) } else { left.append(key) }
            }
            count("times that merged segments were deleted")
            note("deletes \(old.count - left.count) of \(old.count) merged segments")
            if !left.isEmpty { merged.append((left, new)) }
            return
        }
        let start = "\(graph.hex)/", keys = World.keys(graph)
        let logs = Dictionary(grouping: await bucket.keys.filter { $0.hasPrefix(start + "ops/") }) {
            $0.prefix(through: $0.lastIndex(of: "/")!)
        }.filter { $0.value.count > 1 }.sorted { $0.key < $1.key }
        guard let log = logs.randomElement(using: &random)?.value.sorted() else { return }
        let from = Int.random(in: 0..<log.count - 1, using: &random)
        let chosen = log[from...Int.random(in: from + 1..<log.count, using: &random)]
        var device: DeviceID?, first = UInt64.max, last: UInt64 = 0
        var changes: [Data] = [], old: [String] = []
        for key in chosen {
            guard let name = ObjectName(path: String(key.dropFirst(start.count))),
                case .segment(let of, let positions, _) = name,
                let object = await bucket.object(key), let plain = try? keys.open(object, as: name)
            else { continue }
            var rest = try LogSegment.Changes(of: ByteSource(plain))
            while let change = try rest.next() {
                let bytes = try change.read(0..<change.count)
                if !changes.contains(bytes) { changes.append(bytes) }
            }
            (device, first) = (of, min(first, positions.lowerBound))
            last = max(last, positions.upperBound)
            old.append(key)
        }
        guard let device, old.count > 1 else { return }
        if random.chance(0.2) { changes.shuffle(using: &random) }
        let plain = LogSegment.encode(
            graph: graph, device: device, positions: first...last, operations: changes)
        var tagger = keys.segmentTagger
        tagger.update(plain)
        let name = ObjectName.segment(
            device: device, positions: first...last, tag: tagger.tagPrefix)
        let object = try keys.seal(plain, as: name)
        try await bucket.put(
            "\(start)merged/v1/\(device.hex)/\(last)", .data(random.chance(0.5) ? object : plain))
        guard random.chance(0.8) else { return }
        try await bucket.put(start + name.path, .data(object))
        merged.append((old.filter { $0 != start + name.path }, start + name.path))
        note("merges \(old.count) segments of \(device.hex.prefix(4)), \(changes.count) changes")
        count("merged segments")
    }

    func lose() async throws {
        let kind = faults.contains("loss") && random.chance(0.7) ? "/ops/" : "/devices/"
        let keys = await faulty.keys.filter { $0.contains(kind) }
        guard let key = keys.randomElement(using: &random) else { return }
        try await faulty.delete(key)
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
        let files = await faulty.keys.filter { $0.contains("/blobs/") }.sorted()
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
        if leaves {
            // Otherwise a program would refuse, or it would be a move.
            guard try await store.syncState().place == d.entry.place, d.entry.origin == nil else {
                return
            }
        }
        if try await store.syncState().isRetired || d.entry.isStopped { return }
        try await askFor(d, store)
        try await store.requestRepair()
        note("\(d.name) is asked for a repair")
        count("repairs")
    }

    /// The files that must be in the bucket after a repair
    func askFor(_ d: Device, _ store: LogStore) async throws {
        let graph = try await store.syncState().graph
        var files: Set<String> = []
        for node in try await store.nodes() {
            for version in try await store.dataVersions(of: node) {
                if case .content(let hash, _, nil) = version.content, store.blobs.contains(hash) {
                    files.insert(blobName(hash, in: graph))
                }
            }
        }
        (d.asked, d.askedAt) = (files, place(graph, d.entry.remote.remote))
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

    /// Something that happens while faults do
    func step() async throws {
        if faults.contains("keys"), random.chance(0.05) { try await syncKeys() }
        let d = devices.filter { !$0.isBusy }.randomElement(using: &random)!
        if faults.contains("damage") {
            stepping = d
            if faults.contains("lost") {
                if random.chance(0.08) { return try await loseAndRebuild(d) }
            } else if try await damageBetween(d) { return }
        }
        if faults.contains("many"), random.chance(0.08) {
            for _ in 0..<Int.random(in: 5...40, using: &random) {
                try await edit(d)
                try await pass(d, .now)
            }
        }
        if faults.contains("clocks"), random.chance(0.15) { setClock(d) }
        if faults.contains("rebuild"), random.chance(0.06) { try await rebuild(d) }
        if faults.contains("hidden"), random.chance(0.2) { try await bringBack(d) }
        if leaves {
            losesOld = random.chance(0.5)
            if random.chance(0.08), try await isAtOld(d) {
                if faults.contains("crash"), random.chance(0.6) {
                    crashIn = .random(in: 0..<60, using: &random)
                }
                isOut = faults.contains("outages") && random.chance(0.3)
                try await leave(d)
                (isOut, crashIn) = (false, nil)
                return
            }
        }
        if faults.contains("retire"), random.chance(0.12) {
            if faults.contains("crash"), random.chance(0.4) {
                crashIn = .random(in: 0..<30, using: &random)
            }
            isOut = faults.contains("outages") && random.chance(0.3)
            try await retireOrRejoin(d)
            (isOut, crashIn) = (false, nil)
            return
        }
        if faults.contains("merged"), random.chance(0.08) { try await merge() }
        if faults.contains("pause"), random.chance(0.05) {
            try await pause(d)
            return
        }
        switch Double.random(in: 0..<1, using: &random) {
        case ..<0.4: try await edit(d)
        case ..<0.86:
            if faults.contains("crash"), random.chance(0.3) {
                crashIn = .random(in: 0..<30, using: &random)
            }
            if faults.contains("repair"), random.chance(0.15) { try await ask(d) }
            if faults.contains("stopped"), random.chance(0.3) {
                stopIn = .random(in: 0..<30, using: &random)
            }
            isOut = faults.contains("outages") && random.chance(0.3)
            try await pass(d)
            isOut = false
            (crashIn, stopIn) = (nil, nil)
        case ..<(startsLocal ? 0.885 : 0.88):
            if devices.count < (leaves ? 6 : 4) { try await addDevice() }
        case ..<0.89:
            if faults.contains("gone"), devices.count > 2 {
                close(d)
                devices.removeAll { $0 === d }
                stops[d.name] = nil
                if leaves { try await countLost() } else { mayBeLost.formUnion(d.unsent) }
                // What only it removed, without having sent that, is still there.
                for fact in d.unsentRemovals {
                    removers[fact]?.remove(d.name)
                    if removers[fact]?.isEmpty == true { removed.remove(fact) }
                }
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
            if faults.contains("copy"), devices.count < (leaves ? 7 : 5) { try copy(d) }
        default:
            if faults.contains("restore") {
                try await disk(d)
                if leaves { try await countLost() }
            }
        }
    }

    func run() async throws -> [String] {
        if startsLocal {
            try await beginLocally()
        } else {
            for _ in 0..<(merges ? 4 : 2) { try await addDevice() }
        }
        for _ in 0..<45 { try await tolerate(nil) { try await self.step() } }
        if faults.contains("damage") { return try await endWithDamage() }
        isCalm = true
        var bad0: [String] = []
        note("calm")
        for d in devices { try await bringBack(d) }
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
        if leaves {
            let old = Set(await bucket(World.oldOptions.remote).keys)
            for hash in versions.keys where old.contains(blobName(hash, in: oldGraph)) {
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
        if faults.contains("retire") { try await reviveAll() }
        if leaves {
            // Nobody can merge into a graph that isn't in the bucket yet.
            if await bucket.keys.isEmpty {
                for d in devices where try await !isAtOld(d) { try await pass(d, .now) }
            }
            for d in devices {
                for _ in 0..<5 where try await isAtOld(d) {
                    try await leave(d)
                    // The look before a move can show that it was retired.
                    if faults.contains("retire") { try await reviveAll() }
                }
                if try await isAtOld(d) { bad0.append("\(d.name) can't leave") }
            }
        }
        if faults.contains("retire") { try await reviveAll() }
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
        guard let new = try await addDevice() else {
            throw Impossible(what: "a new device can't join at the end")
        }
        try await syncKeys()
        for _ in 0..<2 { try await pass(new, .now) }
        var bad = self.early + leftBehind + bad0
        if startsLocal { bad += try await leaveOutRefused(heldBy) }
        if faults.contains("rebuild") { for d in devices { try await rebuild(d) } }
        let all = devices.map { tables($0) }
        for (d, own) in zip(devices, all) where own != all[0] {
            let parts = (0..<5).filter { own[$0] != all[0][$0] }
            self.early.append("the tables \(parts) of \(d.name) and \(devices[0].name) differ")
        }
        bad += self.early.filter { !bad.contains($0) }
        var views: [(String, Set<Int>)] = []
        for d in devices { views.append((d.name, try await facts(d))) }
        guard devices.contains(where: { $0 === new }) else { return bad }
        let lacking = try await blobsLacking(new)
        let excused = lacking.intersection(goneFiles)
        if losesSomething, !excused.isEmpty { count("files that nobody had any more") }
        let wrong = losesSomething ? lacking.subtracting(goneFiles) : lacking
        if !wrong.isEmpty { bad.append("the bucket lacks the data \(list(wrong))") }
        if faults.contains("trace") {
            for (node, fact) in nodes where views[0].1.contains(fact) && removed.contains(fact) {
                for d in devices { note("END \(fact): " + tags(d, node)) }
                for d in devices {
                    note("END changes of \(d.name) " + rows(
                        d,
                        """
                        SELECT lower(substr(hex(id),1,8)), state, not_sent,
                          lower(substr(hex(device),1,4)), hlc_wall - 1800000000000
                        FROM change ORDER BY hlc_wall, hlc_counter
                        """))
                }
            }
        }
        if faults.contains("retire"), !losesSomething {
            var shown: Set<DeviceID> = []
            for record in try await open(new).devices() {
                guard let end = record.retired else { continue }
                shown.insert(record.device)
                if !isWaitedFor(Ask(by: end.by, of: record.device, isRejoin: false), at: end.wall) {
                    let known = asks.filter { $0.key.of == record.device }.map {
                        "by \($0.key.by.hex.prefix(4)) rejoin \($0.key.isRejoin): "
                            + "\($0.value.map { end.wall - $0 })"
                    }
                    bad.append("nobody waited for the retirement of \(record.device.hex.prefix(4)) "
                        + "by \(end.by.hex.prefix(4)); asked \(known)")
                }
            }
            let back = retired.subtracting(shown)
            if !back.isEmpty {
                bad.append("the ids \(back.map { $0.hex.prefix(4) }) aren't retired any more")
            }
        }
        for (name, view) in views {
            let gone = added.subtracting(removed).subtracting(mayBeLost).subtracting(view)
            if !gone.isEmpty { bad.append("\(name) lacks edits \(list(gone))") }
            // A removal that a disk took back needn't hold.
            var back = view.intersection(removed).subtracting(view.compactMap { nodeOf[$0] })
            // So does one that an edge has.
            for (edge, fact) in edges where view.contains(fact) {
                back.subtract([edge.source, edge.label, edge.sink].compactMap { nodes[$0] })
            }
            // A device can have removed a node that it only saw through its data, since
            // it hadn't read the change that adds it. That one arrives later, and the
            // removal didn't name it.
            let unread = back.intersection(Set(nodes.values)).subtracting(sawAdd)
            if !unread.isEmpty { count("removed nodes that come back with an add not read before") }
            back.subtract(unread)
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
        // It never reached another device, also if a copy removed it since.
        let left = Set(refused.map(\.name))
        let excused = added.filter { origins[$0]!.isSubset(of: left) }
        // One that went back can have sent them before, and is refused now.
        if !faults.contains("restore"), !excused.isDisjoint(with: shown.union(everShown)) {
            let reached = excused.intersection(shown.union(everShown))
            bad.append("excused edits reached others: \(list(reached))")
        }
        let removedByOthers = removed.filter { !removers[$0]!.isSubset(of: left) }
        let new = excused.subtracting(mayBeLost).subtracting(removedByOthers).subtracting(shown)
        if !new.isEmpty {
            count("runs with edits that a refused copy removed")
            // Each must have been removed by a refused copy.
            let kept = new.filter { removers[$0, default: []].isDisjoint(with: left) }
            if !kept.isEmpty { bad.append("excused, though nobody removed it: \(list(kept))") }
        }
        mayBeLost.formUnion(excused.subtracting(shown))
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
        return Set(blobs.filter { !store.blobs.contains($0) }.compactMap { fact(of: $0, d) })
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
        fatalError("\(library) can't be loaded; build it with swift build -c release")
    }
    setenv("DYLD_INSERT_LIBRARIES", library, 1)
    // Otherwise the order of a set depends on its address.
    setenv("SWIFT_DETERMINISTIC_HASHING", "1", 1)
    var arguments = CommandLine.arguments.map { strdup($0) } + [nil]
    execv(program.path, &arguments)
    fatalError("the program can't start itself again: errno \(errno)")
}

/// Has the main thread run every task, one after another in the order in which they
/// become ready, which would depend on the load with several threads. The stores have
/// queues of their own, which seeded.c puts there too.
func runTasksInTurn() {
    let library = UnsafeMutableRawPointer(bitPattern: -2)
    guard let stores = dlsym(library, "run_stores_on_main_queue") else {
        fatalError("libSeeded.dylib is older than this program")
    }
    unsafeBitCast(stores, to: (@convention(c) () -> Void).self)()
    typealias Original = @convention(thin) (UnownedJob) -> Void
    typealias Hook = @convention(thin) (UnownedJob, Original) -> Void
    guard let hook = dlsym(library, "swift_task_enqueueGlobal_hook") else {
        fatalError("the Swift runtime has no hook for its tasks")
    }
    hook.assumingMemoryBound(to: Hook?.self).pointee = { job, _ in
        MainActor.shared.enqueue(job)
    }
}

let seedRandom = seedRandomSources()
if !World.hasThreads { runTasksInTurn() }
let arguments = Array(CommandLine.arguments.dropFirst())
let first = UInt64(arguments.first ?? "0")!, runs = UInt64(arguments.dropFirst().first ?? "20")!
let faults = Set(arguments.dropFirst(2))
// A run without a fault that was asked for would show nothing.
let known: Set = [
    "requests", "outages", "crash", "between", "copy", "restore", "gone", "status", "plant",
    "back", "older", "empty", "loss", "ends", "files", "repair", "first", "keys", "merge",
    "retire", "pause", "edges", "same", "move", "clocks", "rebuild", "drift", "hidden", "merged",
    "many", "parallel", "stopped", "unstored", "joining", "threads", "kills", "damage",
    "trace", "lost",
]
let wrong = [
    faults.isSubset(of: known) ? nil : "unknown: \(faults.subtracting(known).sorted())",
    faults.contains("first") && !faults.isDisjoint(with: ["merge", "move"])
        ? "first can't be combined with merge or move" : nil,
    faults.contains("keys") && !faults.contains("first") ? "keys needs first" : nil,
    faults.contains("lost") && !faults.contains("damage") ? "lost needs damage" : nil,
    faults.contains("same") && !faults.contains("merge") ? "same needs merge" : nil,
    faults.contains("damage") && !faults.isSubset(of: World.besideDamage)
        ? "damage can only be combined with \(World.besideDamage.sorted())" : nil,
].compactMap { $0 }
if !wrong.isEmpty {
    print(wrong.joined(separator: "\n"))
    exit(2)
}
var seen: [String: Int] = [:]
var failed = 0, stopped = 0, silent = 0, late: [UInt64] = []
for seed in first..<first + runs {
    let world = try World(seed: seed, faults: faults)
    do {
        var bad = try await world.run()
        if faults.contains("kills") {
            world.early = []
            try await world.checkKills()
            bad += world.early
        }
        if faults.contains("trace") {
            print(world.graph.hex, world.steps.joined(separator: "\n"))
        }
        if faults.contains("merged"), !world.stops.isEmpty, !world.losesSomething,
            faults.isDisjoint(with: ["restore", "gone", "status", "plant", "back"]) {
            print("seed \(seed): reports, though nothing was lost", world.stops)
        }
        if !world.stops.isEmpty { stopped += 1 }
        if !world.stops.isEmpty, world.mayBeLost.isEmpty {
            world.count("runs that report, though every edit is there")
        }
        if world.late { late.append(seed) }
        if !bad.isEmpty {
            failed += 1
            if world.stops.isEmpty { silent += 1 }
            if world.stops.isEmpty || failed <= 2 || faults.contains("trace")
                || faults.contains("damage") {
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
