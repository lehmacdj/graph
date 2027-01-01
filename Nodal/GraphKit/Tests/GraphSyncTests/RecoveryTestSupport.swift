import Foundation
import GraphEncryption
import GraphLog
import GraphStore
import Testing
@testable import GraphLogStore
@testable import GraphSync

let oldOptions = RemoteOptions(endpoint: testRemote.endpoint, bucket: testRemote.bucket, prefix: "")
let newOptions = RemoteOptions(
    endpoint: otherRemote.endpoint, bucket: otherRemote.bucket, prefix: "", region: "eu")
let targetGraph = GraphID(uncheckedBytes: Data(repeating: 9, count: 16))

extension LogStore {
    /// Changes with files that aren't sent. While such a change waits for its file,
    /// later ones go on, and other devices can say of it "missing or not sent yet"
    /// (files-beside-changes in docs/storage-sync/discovery-and-upload.md).
    func unsentWithFiles() throws -> Set<Data> {
        Set(
            try db.rows("SELECT n, id FROM change WHERE not_sent = 1")
                .filter { try !readForUpload($0.int(0)).1.isEmpty }.map { $0.blob(1) })
    }

    func lacksNumbers() throws -> Bool { try tables.lacksNumbers() }
}

/// Two buckets, a clock, and the keys of both graphs.
struct World: Sendable {
    /// Stopping at every step takes minutes, so by default the tests skip some.
    static let stepsPerStop = ProcessInfo.processInfo.environment["SYNC_ALL_STOPS"] == nil ? 13 : 1

    let clock = TimeBox()
    let old = HookedStore(InMemoryObjectStore(pageSize: 3))
    let new = HookedStore(InMemoryObjectStore(pageSize: 3))
    let keys = InMemoryGraphKeyStore(testKeys(), testKeys(targetGraph))
    /// Runs before and after every request and write of an entry, and after every
    /// transaction.
    let event = Shared<@Sendable () async throws -> Void>({})
    /// Like `event`, for transactions.
    let commit = Shared<@Sendable () throws -> Void>({})
    /// How long a write waits between two tries to begin.
    let betweenTries = Shared(Duration.milliseconds(10))
    /// For which files the device's own backup leaves out. Set it before there is a machine.
    var setBackupMark = ContentStore.backupMarkOfIPhone
    /// For the engines of all devices. Set it before there is a machine.
    var changeEngine: @Sendable (inout EngineOptions) -> Void = { _ in }

    init() {
        for bucket in [old, new] {
            let hook: HookedStore.Hook = { [event] _, _ in try await event.value() }
            bucket.before(hook)
            bucket.after(hook)
        }
    }

    func bucket(_ remote: SyncRemote) -> HookedStore { remote == otherRemote ? new : old }

    /// Throws at every event after so many, until the returned value is false.
    func stop(after step: Int) -> (events: Shared<Int>, isOn: Shared<Bool>) {
        let events = Shared(0), isOn = Shared(true)
        let stop: @Sendable () throws -> Void = {
            if isOn.value, events.change({ $0 += 1; return $0 }) > step { throw Stopped() }
        }
        event.change { $0 = stop }
        commit.change { $0 = stop }
        return (events, isOn)
    }

    var options: LogStore.Options {
        var options = LogStore.Options.test(now: { [clock] in clock.wall })
        options.didCommit = { [commit] in try commit.value() }
        options.setBackupMark = setBackupMark
        options.betweenTries = { [betweenTries] in try await Task.sleep(for: betweenTries.value) }
        return options
    }

    /// A local graph with nodes, a file, and a file that another one replaced.
    func local(_ graph: GraphID = testGraph, _ byte: UInt8 = 1) async throws -> Machine {
        let store = try LogStore.create(
            at: temporaryGraphDirectory(), graph: graph, options: options)
        let machine = try Machine(self, store.directory)
        try await machine.addNode()
        let node = try await machine.addFile(byte)
        _ = try await machine.addFile(byte + 100, of: node)
        try await machine.addNode()
        return machine
    }

    /// The same, synced.
    func synced(
        _ graph: GraphID, _ remote: RemoteOptions, _ byte: UInt8 = 1
    ) async throws -> Machine {
        let machine = try await local(graph, byte)
        try await machine.add(to: remote)
        try await machine.cycle()
        return machine
    }

    func joined(_ graph: GraphID, _ remote: RemoteOptions) async throws -> Machine {
        let store = try await setup(remote).join(
            graph, at: temporaryGraphDirectory(), in: bucket(remote.remote), options: options)
        let machine = try Machine(self, store.directory, ConfiguredGraph(graph, remote: remote))
        try await machine.cycle()
        return machine
    }

    func setup(_ remote: RemoteOptions) -> SyncSetup {
        SyncSetup(remote: remote.remote, keys: keys, retries: testOptions(clock).retries)
    }

    /// Cycles of all, with complete listings, without an error.
    func settle(
        _ machines: [Machine], _ location: SourceLocation = #_sourceLocation
    ) async throws {
        for _ in 0..<3 {
            clock.advance(by: .seconds(86_400))
            for machine in machines {
                let error = try await machine.cycle()?.error
                #expect(error == nil, sourceLocation: location)
            }
        }
    }

    /// All are equal, have sent everything and complain about nothing, and hold
    /// these changes. Each of them, and a new device, can get every file.
    func expectWhole(
        _ machines: [Machine], in graph: GraphID = targetGraph,
        at remote: RemoteOptions = newOptions, holding changes: Set<Data>,
        files: Set<ContentHash>, _ location: SourceLocation = #_sourceLocation
    ) async throws {
        try await settle(machines, location)
        let contents = try await machines[0].store.contents()
        for machine in machines + [try await joined(graph, remote)] {
            let store = machine.store
            #expect(try await store.graphID() == graph, sourceLocation: location)
            #expect(try await store.contents() == contents, sourceLocation: location)
            #expect(try await store.unsentIDs() == [], sourceLocation: location)
            #expect(try await store.notices() == [], sourceLocation: location)
            #expect(try await store.missingIDs() == [], sourceLocation: location)
            // No program deletes a change, or leaves a number out.
            #expect(try await !store.lacksNumbers(), sourceLocation: location)
            #expect(try await store.syncState().remote == remote.remote, sourceLocation: location)
            #expect(try await store.changeIDs().isSuperset(of: changes), sourceLocation: location)
            let report = try await machine.look()
            #expect(report.isComplete, "\(report)", sourceLocation: location)
            for file in files {
                #expect(try store.blobs.isIntact(file), sourceLocation: location)
            }
        }
    }
}

/// A graph's directory on a device, its configuration entry, and what the sync
/// service does with it: the engine runs as the entry says.
actor Machine: GraphEntry {
    nonisolated let world: World
    /// What clients use. The engine has a store of its own.
    nonisolated let store: LogStore
    private nonisolated let current: Shared<ConfiguredGraph?>
    private(set) var entry: ConfiguredGraph? {
        get { current.value }
        set { current.change { $0 = newValue } }
    }
    private var running: TestDevice?
    private var isChanging = false
    private var failing: RemoteOptions?
    private var canRemoveRequests = true
    private var canFlush = true

    init(_ world: World, _ directory: URL, _ entry: ConfiguredGraph? = nil) throws {
        self.world = world
        current = Shared(entry)
        store = try LogStore(at: directory, options: world.options)
    }

    func read() -> ConfiguredGraph? { entry }

    func change<T: Sendable>(
        _ body: @Sendable (inout ConfiguredGraph?) async throws -> T
    ) async throws -> T {
        while isChanging { await Task.yield() }
        isChanging = true
        defer { isChanging = false }
        try await world.event.value()
        var new = entry
        let result = try await body(&new)
        if let failing, new?.remote == failing { throw POSIXError(.ENOSPC) }
        if !canRemoveRequests, entry?.origin != nil, new?.origin == nil { throw POSIXError(.ENOSPC) }
        entry = new
        running = nil
        try await world.event.value()
        return result
    }

    func flush() async throws {
        try await world.event.value()
        if !canFlush { throw POSIXError(.EIO) }
    }

    /// As the service starts an engine, with the step to a new place. Nil if none may run.
    func device() async throws -> TestDevice? {
        if let running { return running }
        guard let entry, !entry.isStopped else { return nil }
        let device = try await TestDevice(
            world.bucket(entry.remote.remote), world.clock, at: store.directory,
            graph: entry.graph, remote: entry.remote.remote, keys: world.keys,
            change: { [current, world] in
                $0.isStopped = { current.value?.isStopped ?? true }
                world.changeEngine(&$0)
            },
            ofStore: { [world] in
                $0.betweenTries = world.options.betweenTries
                $0.setBackupMark = world.setBackupMark
            })
        device.didCommit.change { [commit = world.commit] in $0 = { try commit.value() } }
        let (_, failure) = try await finishRequest(of: device.store, as: entry)
        // The program has stopped, and doesn't just fail to write.
        if let failure = failure as? Stopped { throw failure }
        running = device
        return device
    }

    func stopEngine() { running = nil }

    /// Changes the entry as an editor would.
    func set(_ entry: ConfiguredGraph?) {
        self.entry = entry
        running = nil
    }

    func failWrites(to remote: RemoteOptions?) { failing = remote }
    func setCanRemoveRequests(_ can: Bool) { canRemoveRequests = can }
    func setCanFlush(_ can: Bool) { canFlush = can }

    @discardableResult
    func cycle(_ occasion: SyncEngine.Occasion = .now) async throws -> SyncEngine.Cycle? {
        try await device()?.engine.completeCycle(occasion)
    }

    /// The same directory after a stop of all programs.
    func restarted() throws -> Machine {
        running = nil
        return try copied(entry)
    }

    nonisolated func copied(_ entry: ConfiguredGraph? = nil) throws -> Machine {
        let copy = temporaryGraphDirectory("copy")
        try FileManager.default.createDirectory(
            at: copy.deletingLastPathComponent(), withIntermediateDirectories: true)
        try FileManager.default.copyItem(at: store.directory, to: copy)
        return try Machine(world, copy, entry)
    }

    // MARK: What a user does

    nonisolated func addNode() async throws { try await store.write { _ = try $0.createNode() } }

    @discardableResult
    nonisolated func addFile(_ byte: UInt8, of node: NodeID? = nil) async throws -> NodeID {
        let content = try store.content(Data(repeating: byte, count: 3_000))
        return try await store.write {
            let node = try node ?? $0.createNode()
            try $0.setData(content, of: node)
            return node
        }
    }

    func add(to remote: RemoteOptions, canLook: Bool = true) async throws {
        _ = try await world.setup(remote).add(
            store, to: canLook ? world.bucket(remote.remote) : nil)
        let graph = try await store.graphID()
        try await change { $0 = ConfiguredGraph(graph, remote: remote) }
    }

    func look() async throws -> LeavingReport {
        let look = try await LastLook.begin(store, configured: entry?.place)
        var problem: String?
        for _ in 0..<30 {
            switch try await look.advance() {
            case .ended(let report): return report
            case .waiting(let now): problem = now
            }
            if let engine = try await device()?.engine {
                _ = try await engine.completeCycle()
                _ = try await engine.serveWants()
            }
            world.clock.advance(by: .seconds(40))
        }
        return try await look.giveUp(problem ?? "It took too long (test)")
    }

    nonisolated var recovery: GraphRecovery {
        var recovery = GraphRecovery(store, entry: self)
        recovery.patience = .milliseconds(50)
        return recovery
    }

    nonisolated func planMerge(
        into graph: GraphID = targetGraph, at remote: RemoteOptions = newOptions
    ) async throws -> GraphRecovery.Plan {
        try await recovery.planMerge(
            into: graph, at: remote, in: world.bucket(remote.remote), keys: world.keys,
            retries: testOptions(world.clock).retries)
    }

    /// - Parameter graph: nil for a move.
    nonisolated func plan(into graph: GraphID?) async throws -> GraphRecovery.Plan {
        if let graph { return try await planMerge(into: graph) }
        return try await recovery.planMove(to: newOptions, in: world.new)
    }

    /// The request of a merge or a move, for a user who agrees to everything.
    @discardableResult
    func ask(into graph: GraphID?) async throws -> LeavingReport? {
        let plan = try await plan(into: graph)
        let report = plan.needsLook ? try await look() : nil
        try await recovery.carryOut(plan, after: report)
        return report
    }

    /// The same, with the start of the next engine, which goes to the new place.
    @discardableResult
    func leave(into graph: GraphID?) async throws -> LeavingReport? {
        let report = try await ask(into: graph)
        _ = try await device()
        return report
    }

    /// Whether it syncs with the new bucket, as far as the database knows.
    nonisolated func hasLeft(for graph: GraphID = testGraph) async throws -> Bool {
        let state = try await store.syncState()
        return state.graph == graph && state.mode == .synced && state.remote == otherRemote
            && !state.isFirstSyncPending
    }

    nonisolated func files() async throws -> Set<ContentHash> {
        var files: Set<ContentHash> = []
        var last: Int64? = 0
        while let from = last {
            let found = try await store.filesInLog(after: from, through: .max)
            files.formUnion(found.files.keys)
            last = found.next
        }
        return files
    }

    nonisolated func heldFiles() async throws -> Set<ContentHash> {
        try await files().filter { store.blobs.contains($0) }
    }
}
